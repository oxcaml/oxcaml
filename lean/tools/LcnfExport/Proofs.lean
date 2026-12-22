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

import LcnfExport.Casts
import Lean

/-!
The check of the proofs of a module of the program.

The check of casts (see Casts.lean) trusts a hypothesis: a proof that a
function, a `match` or a parameter binds is not examined where a cast uses
it. That is sound only if every proof that the code of the program can pass
is genuine. This check makes it so. A module of the program is rejected if
a declaration of it, or a declaration of the program that it uses, depends
on `sorry`, on an axiom other than Lean's three standard axioms, or on a
proof that unchecked code makes.

The search starts from every declaration of the module that is not a
theorem. It follows each reference, in a type or in a value, to a
declaration of the program, of any module, and examines that declaration in
the same way. A theorem is therefore examined where a declaration uses it,
and a theorem that nothing uses is not. The declarations of Lean's
libraries are trusted: the search does not go into them, and only a
reference from the program to one of their axioms is rejected.

The start is not the set of the declarations with compiled code, because
the code of a declaration is not always compiled from its own value: Lean
compiles `f._unsafe_rec` for a recursive function `f`, the implementation
for a declaration with `@[implemented_by]`, and the other side of a
`@[csimp]` theorem. Each of these is a declaration that is not a theorem,
and is a start in its own module. A `@[csimp]` theorem is used by the
compiler without a reference, so it is a start too. The search also
follows these replacements from a declaration that it examines, as it
follows a reference.

The search does not rely on what was checked when another module of the
program was compiled: it examines the declarations of that module that this
one uses. Each declaration is examined once in a run of the exporter.

An unchecked declaration is one of which Lean's kernel does not check that
it ends: an `unsafe` declaration, and the definition `f._unsafe_rec` that
Lean makes for the code of a recursive function, which a program can name.
A proof that refers to such a declaration shows nothing:
`unsafe def forged : A = B := forged` is accepted by Lean for every `A` and
`B`, and so is a proof that unfolds a function that does not end.

lean/doc/LEAN-SEMANTIC-DIFFERENCES.md states the rule, and what it does not
cover.
-/

open Lean Meta

namespace LcnfExport

/-- Whether Lean's kernel does not check that the constant ends: it is
unsafe, or it is a definition that Lean makes for the code of a recursive
function. -/
def isUnchecked (env : Environment) (n : Name) : Bool :=
  match env.find? n with
  | some info => info.isUnsafe || info.isPartial
  | none => false

/-- The unchecked constant to which a proof in the value of the unchecked
declaration `info` refers, if there is one. A proof is a subterm whose type
is a proposition. For a definition that Lean makes for a recursive function,
the definitions of its own group do not count: Lean elaborates the body
with the functions of the group as variables, so a proof in it holds for
any functions of their types.

The value of a `let` replaces its variable. A local function is not
replaced by its body where it is applied, so no subterm is copied: each
subterm is visited at most once in each scope, and only if it refers to
such a constant. -/
partial def uncheckedProof? (info : ConstantInfo) : MetaM (Option Name) := do
  let env ← getEnv
  if !(info.isUnsafe || info.isPartial) then return none
  let some value := info.value? (allowOpaque := true) | return none
  let group := if info.isPartial then info.all else []
  let unchecked? (e : Expr) : Option Name :=
    (e.find? fun c =>
      c.isConst && isUnchecked env c.constName!
        && !group.contains c.constName!).map (·.constName!)
  if (unchecked? value).isNone then return none
  let found ← IO.mkRef none
  let rec visit (e : Expr) : StateRefT (Std.HashSet Expr) MetaM Unit := do
    if (← found.get).isSome || (← get).contains e then return
    modify (·.insert e)
    let some n := unchecked? e | return
    if ← isProof e then
      found.set (some n)
      return
    match e with
    | .app .. =>
      visit e.getAppFn
      e.getAppArgs.forM visit
    | .lam n type body bi | .forallE n type body bi =>
      visit type
      withLocalDecl n bi type fun x => visit (body.instantiate1 x)
    | .letE _ type value body _ =>
      visit type
      visit value
      -- The value replaces the variable, so that a proof that takes a
      -- field of the variable is seen to use what computes the value.
      visit (body.instantiate1 value)
    | .mdata _ e | .proj _ _ e => visit e
    | _ => return
  (visit value).run' {}
  found.get

/-- The constants to which a declaration refers, in its type and in its
value, and the constructors of an inductive type, as for `#print axioms`.
The implementation of a declaration with `@[implemented_by]` is one of
them. -/
def references (env : Environment) (n : Name) (info : ConstantInfo) :
    Array Name := Id.run do
  let mut found := info.type.foldConsts #[] fun c found => found.push c
  if let some value := info.value? (allowOpaque := true) then
    found := value.foldConsts found fun c found => found.push c
  if let .inductInfo type := info then found := found ++ type.ctors
  if let some implementation := Compiler.getImplementedBy? env n then
    found := found.push implementation
  return found

/-- The csimp theorem by which Lean's compiler replaces the constant `n`,
and the constant that replaces it. -/
def replacement (env : Environment) (n : Name) : Array Name :=
  match (Compiler.CSimp.ext.getState env).map.find? n with
  | some entry => #[entry.thmName, entry.toDeclName]
  | none => #[]

/-- Whether a constant belongs to a module of Lean's libraries, as
`library` decides for the name of a module. -/
def ofLibrary (library : Name → IO Bool) (n : Name) :
    StateRefT ProofSearch CoreM Bool := do
  let env ← getEnv
  let some idx := env.getModuleIdxFor? n | return false
  if let some answer := (← get).libraries[idx.toNat]? then return answer
  let answer ← library env.header.moduleNames[idx]!
  modify fun s => { s with libraries := s.libraries.insert idx.toNat answer }
  return answer

/-- What an axiom is called in a message. -/
def axiomInWords (a : Name) : MessageData :=
  if a == ``sorryAx then m!"`sorry`"
  else if isNativeComputationAxiomName a then
    m!"the axiom {.ofConstName a}, which `native_decide` declares for a proof"
  else m!"the axiom {.ofConstName a}"

/-- Why a proof that refers to the unchecked constant `n` shows nothing. -/
def uncheckedInWords (env : Environment) (n : Name) : MessageData :=
  let kind :=
    if (env.find? n).any (·.isUnsafe) then "which is unsafe"
    else "which Lean made for the code of a recursive function"
  m!"{.ofConstName n}, {kind}. Lean does not check what such a declaration \
    computes, so the proof shows nothing."

/-- The reason for which the declaration `root` of a module of the program
is rejected, if there is one: a declaration of the program that `root`
uses, or `root` itself, is or refers to an axiom that is not standard, or
is unchecked and has a proof that refers to an unchecked declaration (see
`uncheckedProof?`). The search goes through the declarations of the program
that were not reached before, each of which is visited once, and does not
go into the modules for which `library` holds. -/
def unprovedIn? (library : Name → IO Bool) (root : Name) :
    StateRefT ProofSearch CoreM (Option MessageData) := do
  let env ← getEnv
  if (← get).seen.contains root then return none
  modify fun s => { s with seen := s.seen.insert root }
  -- Each declaration to examine, with the declaration that refers to it.
  let mut todo := #[(root, root)]
  while !todo.isEmpty do
    let (n, user) := todo.back!
    todo := todo.pop
    let some info := env.find? n | continue
    if info matches .axiomInfo _ then
      if standardAxioms.contains n then continue
      if n == root then
        return some m!"the declaration is an axiom, and Lean's compiler \
          uses it as a theorem with the attribute csimp."
      let through :=
        if user == root then m!"the declaration uses"
        else m!"the declaration depends on {.ofConstName user}, which uses"
      return some m!"{through} {axiomInWords n}."
    -- A csimp theorem of the program can replace a constant of Lean's
    -- libraries.
    let mut used := replacement env n
    if !(← ofLibrary library n) then
      if let some unchecked ← (uncheckedProof? info).run' then
        -- Lean moves a proof of an unsafe declaration into an auxiliary
        -- unsafe declaration. The message names what that proof uses.
        let mut unchecked := unchecked
        let mut auxiliaries := [n]
        while !auxiliaries.contains unchecked do
          auxiliaries := unchecked :: auxiliaries
          let some auxiliary := env.find? unchecked | break
          if ← ofLibrary library unchecked then break
          let some inner ← (uncheckedProof? auxiliary).run' | break
          unchecked := inner
        let inProof :=
          if n == root then m!"a proof in the declaration uses"
          else m!"the declaration depends on {.ofConstName n}, in which a \
            proof uses"
        return some m!"{inProof} {uncheckedInWords env unchecked}"
      used := used ++ references env n info
    for c in used do
      if !(← get).seen.contains c then
        modify fun s => { s with seen := s.seen.insert c }
        todo := todo.push (c, n)
  return none

/-- Checks the proofs of a module of the program (see the top of this
file), unless `allowCastsArg` was given. A module of Lean's libraries is
not checked. -/
def checkModuleProofs (modName : Name) (modIdx : ModuleIdx) :
    ExportM Unit := do
  if (← getOptions).getBool allowCastsName then return
  if ← isToolchainModule modName then return
  let env ← getEnv
  let some data := env.header.moduleData[modIdx.toNat]? | return
  -- A theorem is examined where a declaration uses it. The compiler uses a
  -- csimp theorem without a reference.
  let roots := data.constNames.filter fun n =>
    match env.find? n with
    | some (.thmInfo _) | some (.axiomInfo _) =>
      Compiler.hasCSimpAttribute env n
    | some _ => true
    | none => false
  -- A declaration comes before those that Lean derives from it, so that
  -- the message names it.
  let search : StateRefT ProofSearch CoreM Unit :=
    for root in roots.qsort Name.lt do
      -- A failure of Lean while a declaration is examined is an error that
      -- names the declaration.
      let unproved? ← tryCatchRuntimeEx (unprovedIn? isToolchainModule root)
        fun e => inDecl modName root <|
          if e.isRuntime then
            throwError "the check of proofs failed: {e.toMessageData}"
          else throw e
      if let some reason := unproved? then
        inDecl modName root <| throwError "{reason} Compiled code trusts \
          each proof that it is given, so a declaration of the program \
          must not depend on `sorry`, on an axiom other than Lean's \
          standard axioms or on a proof that unsafe code makes. Remove \
          the dependency, or pass {allowCastsOption} to ocamlopt, which \
          does not check the module: the behaviour of the program is then \
          undefined where it reads a value after a cast by such a proof."
  let examined ← modifyGet fun shared =>
    (shared.proofs, { shared with proofs := {} })
  let ((), proofs) ← search.run examined
  modify fun shared => { shared with proofs }

end LcnfExport
