/-
                                OxCaml
                             Jane Street

                          Apache License 2.0

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Parts of this file are derived from Lean 4, which is
  Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or its
  affiliates, and other contributors, and is released under the Apache
  License, Version 2.0. Those parts have been modified.

  Licensed under the Apache License, Version 2.0 (the "License"); you may
  not use this file except in compliance with the License. You may obtain a
  copy of the License in the file LICENSE in this directory, or at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
  WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
  License for the specific language governing permissions and limitations
  under the License.
-/

import LcnfExport.ClosedTerms
import LcnfExport.Rerun
import Lean

/-!
The lowering of a mono declaration by Lean's own `toImpure` and
`explicitBoxing` passes, and the information that the lowered code no longer
contains, recorded from the mono code.
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- Whether a name is of the form that Lean's `explicitBoxing` pass gives to a
declaration that it creates to hold a boxed constant scalar. A program may
give such a name to one of its own declarations (see `lower`). -/
def isBoxedConstantName (n : Name) : Bool :=
  match n.eraseMacroScopes with
  | .str _ s => s.startsWith "_boxed_const_"
  | _ => false

/-- Records information from the mono code that is no longer present in the
lowered code: the type of each constructor index (see Rerun.lean) and the
variables whose values are known. `known` contains the variables in scope
whose values are known. These include a Boolean in the branches of a match
on it, where Lean uses the variable in place of the constant. Returns the
value of the code, if known. -/
partial def collect (known : Std.HashMap FVarId Known) (c : Code .pure) :
    M (Option Known) := do
  match c with
  | .let d k =>
    if let some typeName := Rerun.indexTypeOf? d.value then
      modify fun s =>
        { s with ctorIdxTypes := s.ctorIdxTypes.insert d.fvarId typeName }
    let known ←
      match knownValue known (← get).knownConsts d.value with
      | some v =>
        modify fun s => { s with known := s.known.insert d.fvarId v }
        pure (known.insert d.fvarId v)
      | none => pure known
    collect known k
  | .fun d k _ =>
    discard <| collect known d.value
    collect known k
  | .jp d k =>
    let result ← collect known k
    discard <| collect known d.value
    return result
  | .cases cs =>
    for a in cs.alts do
      match a with
      | .alt ctorName _ k _ =>
        let known :=
          if ctorName == ``Bool.true then known.insert cs.discr (.bool true)
          else if ctorName == ``Bool.false then
            known.insert cs.discr (.bool false)
          else known
        discard <| collect known k
      | .default k | .ctorAlt _ k _ => discard <| collect known k
    return none
  | .return x => return known[x]?
  | _ => return none

/-- Whether no declaration of the module of `main` refers to `main`. `main`
then runs once, when the program starts, unless another module or OxCaml
code calls it. -/
def mainRunsOnce : CoreM Bool := do
  let env ← getEnv
  let some modIdx := env.getModuleIdxFor? `main | return true
  let decls := monoExt.getModuleIREntries env modIdx
    ++ monoExt.getModuleEntries env modIdx
  return !decls.any fun d => foldDecl d false fun found l =>
    found || match l.value with
      | .const n .. => n == `main
      | _ => false

/-- The closed terms to which the code that Lean generated for the stored
declaration `n` refers. Lean stores the mono code of a declaration as it was
before it moved the closed terms out, and the code of its last phase (the
IR), in which each computation that it moved out is a reference to the
closed term. Such a closed term is not always named after `n`: where an
earlier declaration of the module has the same computation, Lean uses the
closed term that it created for that declaration. Where the code boxes a
closed term that is a scalar, it refers to a boxed constant
(`f._boxed_const_N`) that Lean created, and the code of the boxed constant
refers to the closed term. The references of these boxed constants are
therefore followed. Those of other declarations are not. -/
def usedClosedTerms (n : Name) : CoreM (Array Name) := do
  let env ← getEnv
  let some decl := IR.findEnvDecl env n | return #[]
  let boxed := (IR.collectUsedDecls env [decl]).filterMap fun m =>
    if isBoxedConstantName m && !env.contains m then IR.findEnvDecl env m
    else none
  return (IR.collectUsedDecls env (decl :: boxed.toList)).filter
    (isClosedTerm env)

/-- The stored closed terms whose computations a function `n` that the
rerun lifted out of a declaration can have (see "Code that Lean merged" in
Rerun.lean), or `none` if `n` is not such a function. `partners` contains
each such function with a stored function that Lean's code calls in its
place (see `Tracked.rerun`). The function has a name that Lean did not use,
so Lean stored no closed terms under it. Its code is that of the stored
function, in which the rerun may have kept two computations apart, and Lean
moved the constant subterms of that code into the closed terms of the stored
function, or replaced them by closed terms of earlier declarations that have
the same computations (see `usedClosedTerms`). These are returned. Lean may
have lifted the stored function out of an earlier declaration, so its closed
terms are not found by the name of `n`.

A closed term that computes a constructor index, directly or through
another closed term, is left out. The rerun keeps two computations apart
because of such an index, and one closed term cannot have the types of
both. -/
def liftedClosedTerms (partners : Array (Name × Name)) (n : Name) :
    CoreM (Option (Array Name)) := do
  let stored := partners.filterMap fun (new, stored) =>
    if new == n then some stored else none
  if stored.isEmpty then return none
  let mut names := #[]
  for partner in stored do
    let used := (← ownClosedTerms partner) ++ (← usedClosedTerms partner)
    for name in used do
      let reached ← withClosedTermsUsed #[name]
      let hasIndex ← reached.toArray.anyM fun m => do
        let some d ← getMonoDecl? m | return false
        return Rerun.hasIndex d
      if !hasIndex then names := names.push name
  return some names

/-- The mono declaration `d` with fresh variables, made to refer to the
closed terms that Lean moved out of it (see `useClosedTerms`), and these
closed terms, each with the computation that it replaces. The closed terms of
a `main` that runs once (see `mainRunsOnce`) are left where the stored code
of `main` has them, and the code stored for a closed term already refers to
the closed terms that Lean moved out of it. A function that the rerun
lifted out of a declaration refers to the closed terms of the stored
functions in whose place it is called, which `partners` gives (see
`liftedClosedTerms`). Where two closed terms of the module have the same
code, the declaration refers to the one that Lean used for it.

With `check`, it is an error if a closed term that Lean created for `d` is
not found in the stored code of `d`. A caller that reports no place for an
error does not ask for the check, which `lower` makes for every declaration
that is exported. -/
def useStoredClosedTerms (partners : Array (Name × Name)) (d : Decl .pure)
    (check : Bool := true) :
    CoreM (Decl .pure × Array (Name × Code .pure)) := do
  let env ← getEnv
  let extract : CompilerM (Decl .pure × Array (Name × Code .pure)) := do
    -- The declaration was loaded with the variable identifiers with which it
    -- was compiled, and those created by the passes below could clash with
    -- them.
    let given := d
    let d ← d.internalize
    if isClosedTerm env d.name then return (d, #[])
    -- When `main` runs once, a closed term of `main` is computed once
    -- wherever it stands. Moving it out would only keep its value alive
    -- until the program ends, and some programs build large values there,
    -- which the collector would then traverse at each major collection.
    if d.name == `main && (← mainRunsOnce) then return (d, #[])
    -- Only `d` itself is known of the declarations that Lean compiled
    -- together, which `ExtractClosed.shouldExtractLetValue` takes into
    -- account. The closed terms stored for the module determine the rest.
    let context := { baseName := d.name, sccDecls := #[d] }
    let own ← ownClosedTerms d.name
    let named := (← liftedClosedTerms partners d.name).getD own
    -- Lean can store two closed terms of a module that have the same code
    -- (see `withClosedTermsUsed`), and the cache returns one of them. The
    -- closed terms that Lean used for `d` are made the ones returned: those
    -- that it created for `d`, and those to which its code for `d` refers,
    -- directly or through a boxed constant (see `usedClosedTerms`).
    -- Otherwise a computation of `d` could be replaced by the other closed
    -- term. A closed term whose code refers to the one that Lean used
    -- would then not be found in the code of `d`.
    preferClosedTerms (named ++ (← usedClosedTerms d.name))
    let certain ← withClosedTermsUsed named
    let (value, uses) ← (d.value.mapCodeM useClosedTerms).run { certain }
      |>.run context |>.run' {}
    -- Lean computes each closed term that it created for the declaration
    -- once. A computation that is not found in the stored code would be left
    -- in the declaration, and computed at each use. A declaration that is
    -- exported from the rerun (see Rerun.lean) does not have the stored
    -- code, and the closed terms of the stored code need not occur in it.
    let found ← withClosedTermsUsed (uses.replaced.map (·.1))
    let cached (name : Name) : CoreM Name := do
      let some { value := .code c, .. } ← getMonoDecl? name | return name
      return (getClosedTermName? env c.toExpr).getD name
    let missing? ← if !check then pure none else own.findM? fun name =>
      return !found.contains name && !found.contains (← cached name)
    if let some name := missing? then
      let isStored ← match ← getMonoDecl? d.name, given.value with
        | some { value := .code stored, .. }, .code c =>
          pure ((withoutLevels c).toExpr == (withoutLevels stored).toExpr)
        | _, _ => pure false
      if isStored then
        throwError "Lean moved a computation out of {d.name} into the \
          closed term {name}, which a program computes once, but the code \
          that Lean stored for {d.name} does not have that computation"
    -- As `Decl.extractClosed` does.
    if uses.replaced.isEmpty then return (d, #[])
    return (← Decl.elimDeadVars { d with value }, uses.replaced)
  -- The cache is restored, so that the closed terms found for a declaration
  -- do not depend on the declarations that were visited before it.
  let cache := closedTermCacheExt.getState env
  try extract.run (phase := .mono)
  finally modifyEnv (closedTermCacheExt.setState · cache)

/-- The closed term `name` with the types of the constructor indices of
`computation`, which it replaces in a declaration (see `closedTermOf?`), if
the computation has such an index. -/
def closedTermUse (name : Name) (computation : Code .pure) :
    CoreM (Option (Except String (Decl .pure))) := do
  let hasIndex := foldLets computation false fun found l =>
    found || Rerun.isIndex l.value
  if !hasIndex then return none
  let some stored ← getMonoDecl? name
    | return some (.error s!"the closed term {name} has no code")
  let matching :=
    Rerun.matchDecl (fun _ => false) { stored with value := .code computation }
      stored
  let known := matching.filter fun matching =>
    matching.types.toList.all fun (_, us) =>
      (Rerun.indexType us matches .known _)
  return some <|
    match known with
    | some matching => .ok (Rerun.withTypes matching.types stored)
    | none =>
      .error s!"the closed term {name} replaces a computation whose \
        constructor indices have no types"

/-- The closed terms of a module that compute a constructor index, each with
the types of its indices. `decls` are the other declarations of the module,
with the types of their own indices. A closed term replaces a computation in
each declaration that refers to it, and the types of its indices are those
of that computation. They must be the same in every such declaration, since
Lean uses one closed term for all the computations that have the same mono
code. Otherwise the closed term has no types, and the reason is returned.
`partners` is as for `liftedClosedTerms`. Lean's cache of closed terms must
contain those of the module (see `exportModule`). -/
def closedTermTypes (partners : Array (Name × Name))
    (decls : Array (Decl .pure)) :
    CoreM (NameMap (Except String (Decl .pure))) := do
  let mut types : NameMap (Except String (Decl .pure)) := {}
  for d in decls do
    if !Rerun.hasIndex d then continue
    let (_, replaced) ← useStoredClosedTerms partners d (check := false)
    for (name, computation) in replaced do
      let some use ← closedTermUse name computation | continue
      let same :=
        match types.find? name, use with
        | none, _ => true
        | some (.ok earlier), .ok here => earlier == here
        | _, _ => false
      types := types.insert name <|
        if same then use
        else .error s!"Lean shares the closed term {name} between two \
          computations that take the constructor index of two different \
          types"
  return types

/-!
## Attributes added after a declaration

Lean compiles a declaration in the environment of that moment, and stores
the code. The exporter reads the environment of the end of the module,
which also has the attributes that later `attribute` commands added. The
function of Lean that writes the C code of a module (`emitC`) reads that
final environment too, for a few attributes. The exporter uses the stored
code where `emitC` does, and the final environment where `emitC` does.

- `[init]` and `[builtin_init]`: `emitC` reads the final environment. It
  runs the initialiser of a constant, and not the stored code of the
  constant. The exporter does the same (`ToSexp.decl`, `runsStoredCode`).
  `emitC` runs the initialisers in the order in which Lean compiled their
  declarations, which Lean does not store: see InitOrder.lean.
- `[extern]`: `emitC` reads the final environment at each call, and calls
  the external function. The exporter rejects a declaration whose stored
  form is not that of the final attribute (see `lower`): one that has
  stored code, and one that is stored with another external function.
  Calling the external function instead would also change whether the
  declaration is a value of the unit, how other units refer to it, and its
  boxed version. A declaration that has both an external function and an
  initialiser is rejected too (see `decl` in ToSexp.lean).
- `[export]`: `emitC` reads the final environment to name the C function.
  The exporter reads it to find the declaration that an `[extern]`
  declaration names (`exportedAs?`).
- `[implemented_by]`, `[inline]`, `[noinline]`, `[macro_inline]`,
  `[specialize]`, `[nospecialize]` and `[csimp]`: Lean reads these when it
  compiles a declaration that refers to the marked one, and `emitC` does
  not. The stored code has their effect, and the exporter uses it.
- `[never_extract]`: Lean reads it when it moves closed terms out of a
  declaration, and `emitC` does not. The closed terms stored for the
  module have its effect: see `useClosedTerms`. Lean's `cse` pass reads it
  too. The rerun of the mono passes (Rerun.lean) reads the final
  environment, so it keeps two equal calls of a function that was marked
  after Lean merged them. The rerun then does not give the stored code,
  and a declaration that needs the rerun for a constructor index is
  rejected.
- `[tagged_return]`: Lean reads it when it lowers the marked declaration,
  and `emitC` uses the stored signature. The exporter lowers the
  declaration again, and rejects one whose result the attribute has
  changed since (see `lower`).
-/

/-- Whether the code that Lean stored for the declaration `n` computes the
value of `n` in a program. An attribute added after a declaration (with the
command `attribute`) does not change its stored code. Lean does not run the
stored code of a constant that has an initialiser: the initialiser computes
the constant. It does not run the stored code of a declaration marked
`[extern]` either. A declaration marked `[implemented_by]` is treated in the
same way, although Lean still runs its stored code where a declaration
compiled before the attribute refers to it. -/
def runsStoredCode (n : Name) : CoreM Bool := do
  let env ← getEnv
  return !hasInitAttr env n && !isExtern env n
    && (getImplementedBy? env n).isNone

/-- Lowers one mono declaration, possibly producing auxiliary declarations as
well. Also returns the names of those returned declarations that are
constants without effects, which are only computed if they are used. These
are the declaration itself, if it is a closed term that Lean's
`extractClosed` pass moved out of a declaration, and the constant scalars
that Lean's `explicitBoxing` pass boxed. The boxed constants are those of the
declarations added by `explicitBoxing` whose names start with
`_boxed_const_`. Apart from these, the pass only adds boxed versions
(`f._boxed`), so a declaration of the program with such a name is not
mistaken for a boxed constant.

The declaration is made to refer to the closed terms that Lean moved out of
it (see `useStoredClosedTerms`). These are declarations of the module, which
are lowered separately. A closed term that computes a constructor index must
have the types that the computation gives its indices (see
`closedTermTypes`).

A declaration that was marked `[extern]` after Lean compiled it is rejected
(see "Attributes added after a declaration"), as is one that has both an
external function and an initialiser (see `decl` in ToSexp.lean). -/
def lower (d : Decl .pure) : M (Array (Decl .impure) × NameSet) := do
  let env ← getEnv
  let isExternal :=
    (getExternAttrData? env d.name).any (!·.entries.isEmpty)
  if isExternal && (hasInitAttr env d.name || isIOUnitInitFn env d.name) then
    throwError "the declaration has the attribute [extern] and an \
      initialiser ([init] or [builtin_init]). Lean runs the initialiser, \
      but calls the external function at each use of the declaration, so \
      a program that it builds does not use the result of the \
      initialiser. Remove one of the two attributes."
  match d.value, getExternAttrData? env d.name with
  | .code _, some _ =>
    throwError "the attribute [extern] was added after the declaration. \
      Lean calls the external function, but it stored the code of the \
      declaration, which a program compiled here would run. Give the \
      attribute in the declaration."
  | .extern stored, some final =>
    if stored != final then
      throwError "the attribute [extern] was added after the declaration, \
        which was external already. Lean calls the external function of \
        the last attribute, but it stored the declaration as it was \
        before. Give one attribute [extern], in the declaration."
  | _, none => pure ()
  let isClosed := isClosedTerm env d.name
  let (d, replaced) ← useStoredClosedTerms (← get).partners d
  for (name, computation) in replaced do
    let some use ← closedTermUse name computation | continue
    match (← get).closedTerms.find? name, use with
    | some (.ok expected), .ok here =>
      if expected != here then
        throwError "the closed term {name} computes the constructor index \
          of another type than the computation that it replaces"
    | some (.error cause), _ | _, .error cause => throwError cause
    | none, _ =>
      throwError "the closed term {name} computes a constructor index whose \
        type is not known"
  if let .code c := d.value then
    let result ← collect {} c
    if let (some v, true) := (result, d.params.isEmpty) then
      if ← runsStoredCode d.name then
        modify fun s =>
          { s with knownConsts := s.knownConsts.insert d.name v }
  let act : CompilerM (Array (Decl .impure) × NameSet) := do
    let ds ← withPhase .mono (toImpure.run #[d])
    -- Callers decide whether to use the `_boxed` version of a declaration from
    -- its stored signature, which records borrowed parameters. The
    -- declaration is made to agree with that signature, so that the same
    -- boxed versions are generated here. The signature must otherwise be
    -- that of the lowered declaration. A difference is an error, since
    -- nothing here could choose between the two.
    let ds ← ds.mapM fun (d : Decl .impure) => do
      let some sig ← getImpureSignature? d.name
        | throwError "Lean stored no signature for {d.name}"
      let sameParams := sig.params.size == d.params.size
        && (sig.params.zip d.params).all fun (p, q) => p.type == q.type
      -- `toImpure` reads one attribute of the declaration that it lowers,
      -- `[tagged_return]`, which makes the result `tagged`.
      if sameParams && sig.type != d.type && d.type == ImpureType.tagged then
        throwError "the attribute [tagged_return] was added after the \
          declaration of {d.name}. Lean stored the declaration with a \
          result of type {sig.type}, which a program that it builds uses. \
          Give the attribute in the declaration."
      if !sameParams then
        throwError "the signature that Lean stored for {d.name} has the \
          parameters {sig.params.map (·.type)}, and the code that Lean \
          stored for it has the parameters {d.params.map (·.type)}"
      if sig.type != d.type then
        throwError "the signature that Lean stored for {d.name} has a \
          result of type {sig.type}, and the code that Lean stored for it \
          has a result of type {d.type}"
      let params := Array.zipWith
        (fun (p q : Param .impure) => { p with borrow := q.borrow })
        d.params sig.params
      pure { d with params }
    let boxed ← withPhase .impure (explicitBoxing.run ds)
    let given := ds.foldl (fun names d => names.insert d.name) ({} : NameSet)
    let once := boxed.foldl (init := ({} : NameSet)) fun names d =>
      if isBoxedConstantName d.name && !given.contains d.name then
        names.insert d.name
      else names
    return (boxed, once)
  let (ds, once) ← act.run (phase := .mono)
  return (ds, if isClosed then once.insert d.name else once)

end LcnfExport
