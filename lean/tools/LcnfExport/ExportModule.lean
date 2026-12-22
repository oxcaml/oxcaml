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

import LcnfInterface
import LcnfExport.Casts
import LcnfExport.InitOrder
import LcnfExport.Lower
import LcnfExport.Proofs
import LcnfExport.ToSexp
import Lean

/-!
The export of one module: its code, the description of its interface and
the description of its `main`.
-/

open Lean Compiler LCNF
open LcnfInterface

namespace LcnfExport

/-- The functions that the OxCaml runtime (`Lean_runtime`) defines under a
name under which a declaration of Lean's libraries is exported
(`@[export name]`). For these names, the runtime's function is used instead
of the Lean declaration. If a name is missing here, the only consequence is
that the Lean declaration is used. The test
tests/lcnf/driver/runtime_exports.t checks that the list contains exactly
these names. -/
def runtimeExports : List String :=
  ["lean_decode_decimal_lit", "lean_int_trailing_zeros",
   "lean_nat_big_to_decimal",
   "lean_nat_gcd", "lean_nat_log2", "lean_nat_pow", "lean_nat_powmod",
   "lean_nat_trailing_zeros", "lean_string_any", "lean_string_capitalize",
   "lean_string_contains", "lean_string_drop", "lean_string_dropright",
   "lean_string_foldl",
   "lean_string_front", "lean_string_intercalate", "lean_string_isempty",
   "lean_string_isprefixof", "lean_string_nextwhile", "lean_string_offsetofpos",
   "lean_string_pos_min", "lean_string_pos_sub", "lean_string_posof",
   "lean_string_pushn",
   "lean_string_slice_to_nat", "lean_string_trim", "lean_substring_all",
   "lean_substring_beq", "lean_substring_drop", "lean_substring_extract",
   "lean_substring_front", "lean_substring_get", "lean_substring_isempty",
   "lean_substring_prev", "lean_substring_takewhile", "lean_substring_tostring"]

/-- The Lean declaration exported under a name with `@[export name]`, with
the module that declares it, if there is exactly one such declaration in the
loaded modules. -/
def exportedAs? (name : String) : ExportM (Option (Name × ModuleIdx)) := do
  let table ← match (← get).exported with
    | some table => pure table
    | none =>
      let env ← getEnv
      let mut table : Std.HashMap String (Option (Name × ModuleIdx)) := {}
      for idx in [0:env.header.moduleNames.size] do
        for (n, exportName) in exportAttr.ext.getModuleEntries env idx do
          let key := exportName.toString (escape := false)
          table := table.insert key
            (if table.contains key then none else some (n, idx))
      modify fun s => { s with exported := some table }
      pure table
  return table[name]?.join

/-- The end of the message for a name that two declarations have. -/
def oneNameOnly : String :=
  "The exporter refers to a declaration by its name, and cannot refer to \
    one of two declarations with the same name"

/-- The names that more than one of the loaded modules can have for a
compiled declaration. Lean keeps, for each module, the names of its compiled
declarations that `getModuleIdxFor?` finds in addition to the constants: for
a file without `module`, the declarations that the compiler created, and for
a file under `module`, every compiled declaration, its constants included.
It merges these names into one tree, in which the part below a prefix that
occurs in a single module is that module's own (`ImportedTree.mod`), and
each other node (`merged` or `lazy`) holds an entry if at least one module
has its name (see `mergeLazy` in Lean's `ConstTrie.lean`). A name that two
modules have is therefore the name of such a node with an entry. The
converse does not hold: the node of a name that one module has, and that is
a prefix of a name of another module, also has an entry. -/
partial def namesOfSharedNodes (tree : ImportedTree Unit)
    (names : NameSet := {}) : NameSet :=
  let add (name : Name) (entry? : Option (Unit × Nat)) :=
    if entry?.isSome then names.insert name else names
  match tree with
  | .mod .. => names
  | .merged name entry? children =>
    children.foldl (fun names child => namesOfSharedNodes child names)
      (add name entry?)
  | .lazy name entry? children =>
    children.get.foldl (fun names child => namesOfSharedNodes child names)
      (add name entry?)

/-- See `namesOfSharedNodes`. -/
def inSeveralModules : ExportM NameSet := do
  if let some names := (← get).inSeveral then return names
  let tree := (← getEnv).toKernelEnv.importedExtraConsts.tree
  let names := namesOfSharedNodes tree
  modify fun s => { s with inSeveral := some names }
  return names

/-- The loaded modules that have a compiled declaration named `n`: those in
which Lean stored code or a signature under that name. The stored
declarations of a module are sorted by name. -/
def compiledIn (env : Environment) (n : Name) : Array Nat := Id.run do
  let decl : Decl .pure := { (default : Decl .pure) with name := n }
  let sig : Signature .impure :=
    { (default : Signature .impure) with name := n }
  let declLt (a b : Decl .pure) := Name.quickLt a.name b.name
  let sigLt (a b : Signature .impure) := Name.quickLt a.name b.name
  let mut found := #[]
  for idx in [0:env.header.moduleNames.size] do
    if ((monoExt.getModuleIREntries env idx).binSearch decl declLt).isSome
        || ((monoExt.getModuleEntries env idx).binSearch decl declLt).isSome
        || ((impureSigExt.getModuleIREntries env idx).binSearch sig
          sigLt).isSome
        || ((impureSigExt.getModuleEntries env idx).binSearch sig
          sigLt).isSome then
      found := found.push idx
  return found

/-- Fails if two of the loaded modules each have a declaration named `n`: a
constant in one, and a declaration that Lean's compiler created in the other
(a boxed version, a lifted function, a closed term). The exporter refers to
a declaration by its name, and finds the declaration of a name through the
one module that Lean returns for it (`getModuleIdxFor?`), as Lean's compiler
does. For such a name the other declaration cannot be reached. `modName` is
the module that is exported.

Lean has two tables: the constants, and the names of the compiled
declarations of each module that are not constants of a file without
`module`. The name is rejected if the two tables give different modules for
it. They give the same module where the module of the constant is under
`module` and comes first: the second table then has the constant too (see
`namesOfSharedNodes`). A name that several modules can have in the second
table is therefore searched for in the stored declarations of every loaded
module, and rejected if two modules have it. -/
def checkOneDeclaration (modName n : Name) : ExportM Unit := do
  let env ← getEnv
  let kernel := env.toKernelEnv
  let names := env.header.moduleNames
  let const? := kernel.constants.map₁.findConstModIdxCached? n
  let twoDeclarations (const created : Nat) : ExportM Unit :=
    throwError "module {modName}: the name {n} has two declarations: a \
      constant of the module {names[const]!}, and a declaration that Lean's \
      compiler created in the module {names[created]!}. {oneNameOnly}"
  if let some const := const? then
    if let some created := kernel.importedExtraConsts.findExtraModIdxCached? n
    then
      if const != created then twoDeclarations const created
  if !(← inSeveralModules).contains n then return
  if (← get).inOneOnly.contains n then return
  let found := compiledIn env n
  if found.size > 1 then
    match const? with
    | some const =>
      if let some created := found.find? (· != const) then
        twoDeclarations const created
    | none => pure ()
    throwError "module {modName}: the name {n} has two declarations: one in \
      the module {names[found[0]!]!} and one in the module \
      {names[found[1]!]!}. {oneNameOnly}"
  modify fun s => { s with inOneOnly := s.inOneOnly.insert n }

/-- Whether `s` is the component `stem_N`, as `Name.appendIndexAfter` writes
it (`stem` ends with the underscore). -/
def indexed (stem s : String) : Bool :=
  s.length > stem.length && s.startsWith stem
    && (s.drop stem.length).all Char.isDigit

/-- Fails if a constant of the module `modIdx` has a name of a form that
Lean's compiler makes. The option that accepts unsafe casts does not waive
this check.

Lean's compiler derives declarations from a declaration `f`, and names them
after `f`. It keeps one code for each name, and does not test that it made
a name. A program that declares a constant under such a name can therefore
run the code of one declaration in place of the code of another, and a
theorem about the definition is then false of the code that runs. Nobody
writes such a name by accident, so the constant is rejected whether or not
another declaration has its name. `checkDerivedNames`, which reads the
stored code, does not detect every program in which one has.

A constant with such a name is not the only cause. The compiler can also
make two declarations under one name where the name of a constant ends with
`spec_N`, which is not one of the rejected forms (see `specNamesIn`).
`checkDerivedNames` rejects a module in which it did.

A name of the compiler is recognised by one component. Every component of
the name of the constant is tested, not only the last. The compiler puts
its component before the macro scopes of a hygienic name, a later pass
adds its own component to the name (`f._lam_0._redArg`), and the name of a
specialisation ends with the name of another declaration.

Lean itself adds constants under three other names that the compiler reads.
These names are not tested:

- `f._unsafe_rec`, which Lean's elaborator adds for the code of a recursive
  function. The check of proofs reserves the name (see `reservedFor?`).
- `T.ctorIdx._impl`, the implementation that Lean adds for the constructor
  index of a type `T`, and `T._impl` and `c._impl`, the type and the
  constructors that Lean adds for a type `T` with computed fields. The
  compiler reads the last two only for a type whose `casesOn` has an
  implementation (`ToMono`), which a program can only give with
  `@[implemented_by]`.
- `c._override`, the implementations that Lean adds for a type with
  computed fields. The compiler derives no name of this form: it only
  declines to inline a declaration with such a name. -/
def checkNameForms (modName : Name) (modIdx : ModuleIdx) : CoreM Unit := do
  let env ← getEnv
  let some data := env.header.moduleData[modIdx.toNat]? | return
  let isDerived (c : Name) :=
    match c with
    | .str _ s =>
      -- `f._redArg`: `f` without its unused parameters (`ReduceArity`).
      s == "_redArg"
      -- `f._lam_N`: a function lifted out of `f` (`LambdaLifting`).
      || indexed "_lam_" s
      -- `f._elam_N`: the same, in the base phase (`eagerLambdaLifting`).
      || indexed "_elam_" s
      -- `f._closed_N`: a closed term of `f` (`ExtractClosed`).
      || indexed "_closed_" s
      -- `f._boxed`: the boxed version of `f` (`ExplicitBoxing`).
      || isBoxedName c
      -- `f._boxed_const_N`: a boxed constant of `f` (`ExplicitBoxing`).
      || indexed "_boxed_const_" s
      -- `g._at_.f.spec_N`: `g` specialised in `f` (`Specialize`).
      || s == "_at_"
    | _ => false
  -- A declaration comes before those that Lean derives from it, so that
  -- the message names it.
  let userLt (a b : Name) := (privateToUserName a).lt (privateToUserName b)
  for n in data.constNames.qsort userLt do
    let some c := n.components.find? isDerived | continue
    let name := privateToUserName n
    inDecl modName n <| throwError "the name {name} has a form that Lean's \
      compiler makes: the compiler gives a name with the component {c} to \
      code that it derives from another declaration. It does not test that \
      it made such a name, so the code of one declaration can run in place \
      of the code of another, and a theorem about the definition can be \
      false of the program. Rename {name}."

/-- The constants whose names end with a component `spec_N` and are part of
the name `n`, which Lean's compiler made. The compiler names
`g._at_.f.spec_N` the version of `g` that it specialises for the code of
`f`, and `g` and `f` can themselves be specialisations. Where the name of a
constant ends with `spec_N`, two specialisations can therefore have one
name: `f._at_.g.spec_0._at_.h.spec_0.spec_0` is `f` specialised for the
specialisation of the constant `g.spec_0` for `h`, and it is the
specialisation of `f` for `g`, specialised for the constant `h.spec_0`. -/
def specNamesIn (env : Environment) (n : Name) : Array Name := Id.run do
  let parts := n.components.toArray
  let mut found := #[]
  for i in [0:parts.size] do
    let mut c := Name.anonymous
    for part in parts[i:] do
      c := c.appendCore part
      let isSpec := match part with
        | .str _ s => indexed "spec_" s
        | _ => false
      if isSpec && env.contains c && !found.contains c then
        found := found.push c
  return found

/-- Fails if the module `modIdx` has two compiled declarations of one name,
or a constant that Lean did not compile under the name of a declaration
that Lean's compiler made. `stored` contains the names of the mono
declarations of the module.

Lean's compiler makes declarations that are not constants, under names that
it derives from the name of a declaration `f`:

- `f._redArg`, without the parameters that `f` does not use (`ReduceArity`);
- the lifted functions `f._lam_N` and `f._elam_N` (`LambdaLifting`);
- the specialisations `g._at_.f.spec_N` of `g` (`Specialize`);
- the closed terms `f._closed_N` (`ExtractClosed`);
- the boxed version `f._boxed` and the boxed constants `f._boxed_const_N`
  (`ExplicitBoxing`).

Of these passes, only `LambdaLifting` looks for a name that has no code. A
program can declare a constant under such a name, before or after `f`.
Lean keeps one mono declaration and one signature for a name, so one of the
two declarations then has the code of the other, and a theorem about the
definition can be false of the code that runs.

The test does not depend on the forms of these names. It relies on what
Lean stores:

- The stored IR has one declaration for each declaration that Lean
  compiled, in the order of their names. A name under which Lean compiled
  two declarations is there twice, and is rejected whatever the code of
  the two: declarations with the same printed code can differ in the types
  of their constructor indices. Such a name has one of three causes:
  - a constant of the program has a name that the compiler also made;
  - the compiler made two declarations under one name (see `specNamesIn`);
  - a metaprogram made Lean compile a declaration a second time
    (`Lean.Compiler.compile`). The exporter does not compare the code of
    the two compilations.
- Lean compiles definitions and opaque constants only, and stores base code
  for each constant that it compiles. A constant of another kind that has
  mono code, and a constant that has mono code and no base code, were not
  compiled. A theorem and a `noncomputable` definition are not. The mono
  code is then that of a declaration that the compiler made. Compiled code
  that refers to a constructor of that name would call that declaration,
  and the exporter would take the declaration for the constant (see
  `isClosedTerm`).

Two cases are not detected here. `checkNameForms` rejects the constant in
each:

- A definition that Lean did not compile, under the name of a
  specialisation or of a function `f._elam_N`, which Lean creates in the
  base phase. Compiled code can refer to such a definition as an
  implementation (`@[implemented_by]`).
- A declaration that Lean derives from a constant that it creates and
  compiles on demand, such as the splitter of a matcher. The stored IR
  then has one declaration for the name, that of the constant of the
  program, and the stored mono code is that of the derived declaration.

A boxed version and a boxed constant have no mono code. `exportModule`
rejects the name of one that another declaration has. -/
def checkDerivedNames (modName : Name) (modIdx : ModuleIdx)
    (stored : Array Name) : CoreM Unit := do
  let env ← getEnv
  let derived := "and one that Lean's compiler made from another \
    declaration. The compiler derives names of this form from the name of \
    a declaration f (f._redArg, f._lam_0, f._closed_0, f._boxed and \
    others)."
  let mut twice := #[]
  for decls in #[IR.declMapExt.getModuleIREntries env modIdx,
      IR.declMapExt.getModuleEntries env modIdx] do
    for i in [1:decls.size] do
      if decls[i]!.name == decls[i - 1]!.name then
        twice := twice.push decls[i]!.name
  -- The message names a constant, which the program can rename, in
  -- preference to a declaration derived from it, and a declaration in
  -- preference to its boxed version.
  if let some n := twice.find? env.contains
      <|> twice.find? (!isBoxedName ·) <|> twice[0]? then
    let two := s!"Lean compiled two declarations under the name {n} in \
      this module, and keeps one code for a name. The code of one can \
      therefore run in place of the code of the other, and a theorem about \
      a definition can be false of the program."
    if env.contains n then
      inDecl modName n <| throwError "{two} Either Lean's compiler made a \
        declaration under this name from another declaration (to the name \
        of that declaration it adds _redArg, _lam_0, _closed_0, _boxed or \
        another component), or a metaprogram compiled this declaration a \
        second time (Lean.Compiler.compile). The exporter does not compare \
        the code of the two. Rename {n}, or remove the second compilation."
    let specs := (specNamesIn env n).map privateToUserName
    if specs.isEmpty then
      inDecl modName n <| throwError "{two} Lean's compiler made both \
        from other declarations. {oneNameOnly}."
    inDecl modName n <| throwError "{two} Lean's compiler made both from \
      other declarations. It ends the name of a specialisation with a \
      component spec_N, and can give one name to two specialisations where \
      the name of a declaration of the program ends with such a component. \
      Rename {" and ".intercalate (specs.map toString).toList}."
  for n in stored do
    let some info := env.find? n | continue
    let some d ← getMonoDecl? n | continue
    let compilable := info matches .defnInfo _ | .opaqueInfo _
    -- A constant of another kind can have the attribute `[extern]`.
    if (d.value matches .code _ && !compilable)
        || (← getBaseDecl? n).isNone then
      inDecl modName n <| throwError "the name {n} has two declarations in \
        this module: this one, which Lean did not compile, {derived} The \
        code that Lean stored under the name is that of the second. \
        {oneNameOnly}. Rename {n}."

/-- The Lean declaration to call in place of a declaration marked
`@[extern "name"]`, when `name` is not a function of the runtime but the name
under which a Lean declaration is exported with `@[export name]`. This is
Lean's way of declaring a function before the module that defines it.

The replacement is only made when the two declarations have results of the
same type and parameters of the same types, and when the Lean declaration
belongs either to the module being exported or to one of `imported` (the
modules that it imports, directly or indirectly). Units cannot depend on
each other cyclically, so a unit cannot call a declaration of a module that
comes after it. In the other cases the declaration remains an external
function. The parameters compared are those that are passed to a C function
(see `isPassed`): a proof that only one of the two declarations takes does
not prevent the replacement.

The call is made by the name of the Lean declaration, and the declaration of
a name is found through the module that Lean returns for the name. The export
fails if that module is not the one that exports the declaration: another
module then has a declaration of the same name, which Lean's compiler
created, and the call would reach that one. -/
def exportTarget? (modIdx : ModuleIdx) (imported : Std.HashSet Nat)
    (d : Decl .impure) : ExportM (Option Name) := do
  let .extern data := d.value | return none
  let some (.standard _ fn) := getExternEntryFor data `c | return none
  if runtimeExports.contains fn then return none
  let some (target, declared) ← exportedAs? fn | return none
  if target == d.name then return none
  let env ← getEnv
  let some idx := env.getModuleIdxFor? target | return none
  if idx != declared then
    let names := env.header.moduleNames
    inDecl names[modIdx]! d.name <| (throwError
      "the external function {fn} is the declaration {target} of the \
      module {names[declared]!}, which exports it under that name, and the \
      module {names[idx]!} has another declaration named {target}. \
      {oneNameOnly}" : CoreM Unit)
  if ← inModuleNotCompiled target then return none
  if idx != modIdx && !imported.contains idx.toNat then return none
  let some sig ← getImpureSignature? target | return none
  let expected := sig.params.filter isPassed
  let given := d.params.filter isPassed
  let sameTypes := expected.size == given.size && sig.type == d.type
    && (expected.zip given).all fun (p, q) => p.type == q.type
  return if sameTypes then some target else none

/-- The first of `n.stem`, `n.stem_1`, `n.stem_2`, ... that is not `taken`.
This gives a name, used by nothing else, for a declaration that the exporter
creates for the declaration `n`. As with most names that the compiler derives
(not the boxed version, whose `_boxed` comes last), the new component comes
before the macro scopes of a hygienic name. -/
def freshUnder (taken : Name → Bool) (n : Name) (stem : String) : Name :=
  Id.run do
    let mut name := n ++ Name.mkSimple stem
    let mut i := 0
    while taken name do
      i := i + 1
      name := n ++ Name.mkSimple s!"{stem}_{i}"
    return name

/-- The name of the constant that represents the result of an `initialize`
action. The name is derived from that of the action, and differs from the
name of every declaration. -/
def runName (env : Environment) (action : Name) : Name :=
  freshUnder env.contains action "_run"

/-- The declaration of which `n` is the `_boxed` version, or `n` itself if it
is not a boxed version. A declaration that the program itself names
`f._boxed` is not a boxed version. -/
def baseName (env : Environment) (n : Name) : Name :=
  match n with
  | .str p "_boxed" => if env.contains n then n else p
  | _ => n

/-- The unit that provides a declaration, if the declaration is not compiled
with the current module. -/
def importedFrom? (current : ModuleIdx) (n : Name) : CoreM (Option String) := do
  let env ← getEnv
  let some idx := env.getModuleIdxFor? n | return none
  if idx == current then return none
  let some modName := env.header.moduleNames[idx]? | return none
  -- A function of the runtime is called directly from every unit. A constant
  -- that an `initialize` action computes also has no code, but belongs to its
  -- module.
  let base := baseName env n
  if let some d ← getMonoDecl? base then
    if d.value matches .extern .. && (← initFn? base).isNone then return none
  return some (unitName modName)

/-- A reference to a declaration compiled in another unit. -/
def importDecl (n : Name) (unit : String) : M (Option Sexp) := do
  let base := baseName (← getEnv) n
  let boxed := base != n
  let some sig ← getImpureSignature? base | return none
  -- As Lean does for boxed versions: scalars become objects.
  let boxedType (type : Expr) :=
    match boxed, type with
    | false, _ => type
    | true, .const n _ =>
      if [`obj, `tobj, `tagged, `lcErased].contains n then type
      else if n == `lcVoid then .const `tagged []
      else .const `tobj []
    | true, _ => type
  let ps ← params sig.params boxedType
  return some <| .block #[.atom "decl", .name n, .atom "dep", ps,
      .type (boxedType sig.type), .form "noloc", .atom "default"]
    #[.form "import" #[.str unit]]

/-- Closed terms that have been lowered and are not yet printed. Each has
its text and the declarations to which it refers. -/
abbrev PendingClosedTerms := NameMap (String × Array Name)

/-- Prints those of the declarations `names` that are pending closed terms,
each after the pending closed terms to which it refers. Returns the closed
terms that are still pending, and the declarations to which the printed ones
refer. -/
def printClosedTerms (h : IO.FS.Handle) (names : Array Name)
    (pending : PendingClosedTerms) :
    IO (PendingClosedTerms × Array Name) := do
  let mut pending := pending
  let mut stack := names
  let mut deps := #[]
  while !stack.isEmpty do
    let n := stack.back!
    match pending.find? n with
    | none => stack := stack.pop
    | some (text, refs) =>
      let earlier := refs.filter pending.contains
      if earlier.isEmpty then
        h.putStr text
        pending := pending.erase n
        deps := deps ++ refs
        stack := stack.pop
      else stack := stack ++ earlier
  return (pending, deps)

/-- Makes Lean's cache of closed terms, which is indexed by their code,
contain exactly the closed terms among the declarations `names` of a module.
Returns these closed terms. -/
def cacheClosedTerms (names : Array Name) : CoreM (Array Name) := do
  let env ← getEnv
  modifyEnv fun env => closedTermCacheExt.setState env {}
  let mut closed := #[]
  for n in names do
    if isClosedTerm env n then
      if let some { value := .code c, .. } ← getMonoDecl? n then
        modifyEnv (cacheClosedTermName · c.toExpr n)
        closed := closed.push n
  return closed

/-- The stored declarations of the loaded modules that need the types of
constructor indices, each with the outcome of the rerun (see `Rerun.run`). -/
def trackedDecls : ExportM (NameMap Tracked) := do
  if let some table := (← get).tracked then return table
  let table ← Rerun.run
  modify fun s => { s with tracked := some table }
  return table

/-- The message for a declaration whose constructor indices have no types,
for the reason `cause`. -/
def noIndexTypes (cause : String) : CoreM α :=
  throwError "cannot compile a constructor index ([T.ctorIdx], which \
    derived instances also use): Lean's compiled code does not name the \
    type, and the exporter cannot take it from a rerun of Lean's compiler: \
    {cause}"

/-- The functions that the rerun lifted out of those of the stored
declarations `stored` that are exported from it, each with a stored function
in whose place it is called (see `Tracked.rerun`). -/
def liftedPartners (table : NameMap Tracked) (stored : Array (Decl .pure)) :
    Array (Name × Name) :=
  stored.flatMap fun d =>
    match table.find? d.name with
    | some (.rerun _ _ partners) => partners
    | _ => #[]

/-- The stored closed terms that no exported code uses, because the
declaration out of which Lean moved them is exported from the rerun (see
`Tracked.rerun`) or is a lifted function that is not exported
(`Tracked.unused`), and the code that is exported in its place does not have
their computations. `stored` contains the stored declarations of the module,
and `lifted` the functions that the rerun lifted. A closed term whose
computation an exported declaration has is used, directly or through
another closed term. Lean's cache of closed terms must contain those of the
module (see `exportModule`). -/
def unusedClosedTerms (table : NameMap Tracked) (stored : Array (Decl .pure))
    (lifted : Array (Decl .pure)) : CoreM NameSet := do
  let env ← getEnv
  let isReplaced (n : Name) :=
    table.find? n matches some (.rerun ..) | some .unused
  let candidates := stored.filter fun d =>
    isClosedTerm env d.name
      && (isReplaced (Rerun.origin env d.name)
        || isReplaced (parentName d.name))
  if candidates.isEmpty then return {}
  let exported := lifted ++ stored.filterMap fun d =>
    if isClosedTerm env d.name then none
    else
      match table.find? d.name with
      | some (.decl tracked) | some (.rerun tracked ..) => some tracked
      | some .unused | some (.refused _) => none
      | none => some d
  let partners := liftedPartners table stored
  let mut used := #[]
  for d in exported do
    let (_, replaced) ← useStoredClosedTerms partners d
    used := used ++ replaced.map (·.1)
  let reached ← withClosedTermsUsed used
  return candidates.foldl (init := {}) fun unused d =>
    if reached.contains d.name then unused else unused.insert d.name

/-- The declaration to export for the stored declaration `d`: `d` itself,
with the types of its constructor indices if it needs them, or the
declaration of the rerun that replaces it (see `Tracked`). Returns `none` if
`d` is not exported. `closedTerms` contains the closed terms of the
module. -/
def withIndexTypes (table : NameMap Tracked)
    (closedTerms : NameMap (Except String (Decl .pure))) (d : Decl .pure) :
    CoreM (Option (Decl .pure)) := do
  if isClosedTerm (← getEnv) d.name then
    match closedTerms.find? d.name with
    | some (.ok tracked) => return some tracked
    | some (.error cause) => noIndexTypes cause
    | none => return some d
  match table.find? d.name with
  | some (.decl tracked) | some (.rerun tracked ..) => return some tracked
  | some .unused => return none
  | some (.refused cause) => noIndexTypes cause
  | none => return some d

/-- Exports one module. Returns the modules on which its unit depends: first
those to be initialised before it (see `initImports`), in that order, then the
others to which it refers. Also returns the description of the interface of
the unit (see `describeInterface`). -/
def exportModule (modName : Name) (out : System.FilePath) :
    ExportM (Array Name × String) := do
  -- Auxiliary declarations created during lowering are shared by content,
  -- but those created for another module are not available to this one.
  modifyEnv fun env => auxDeclCacheExt.toEnvExtension.setState env ([], {})
  let env ← getEnv
  let some modIdx := env.getModuleIdx? modName
    | throwError "module {modName} is not loaded; check that {modName}.olean \
      is in LEAN_PATH"
  checkNameForms modName modIdx
  let (roots, mliState) ← selectRoots modIdx
  let notCompiled ← checkModuleCasts modName modIdx
  checkModuleProofs modName modIdx
  let types : NameMap Root :=
    roots.foldl (fun m root => m.insert root.decl root) {}
  let h ← IO.FS.Handle.mk out .write
  h.putStr (Sexp.form "lcnf" #[.num formatVersion, .hint modName]).render
  let initialisers ← initialisers modIdx
  let actions := initialisers.filterMap fun (n, isAction) =>
    if isAction then some n else none
  -- Every declaration of the module is compiled, since other modules may
  -- refer to any of them.
  let all := (monoExt.getModuleIREntries env modIdx
      ++ monoExt.getModuleEntries env modIdx).map (·.name)
  -- A declaration is found from its name, through the module that Lean
  -- returns for the name. Where that is another module, which has a
  -- declaration of the same name, the declaration of this module cannot be
  -- reached.
  for n in all do
    let some idx := env.getModuleIdxFor? n | continue
    if idx != modIdx then
      throwError "module {modName}: the name {n} has two declarations: one \
        in this module and one in the module \
        {env.header.moduleNames[idx]!}. {oneNameOnly}"
  checkDerivedNames modName modIdx all
  let own := all.filter (!isClosedTerm env ·)
  -- The closed terms that Lean moved out of the declarations of the module
  -- when it compiled them. Lean's cache of closed terms, which is indexed by
  -- their code, is made to contain exactly these (see `closedTermOf?`).
  -- They are lowered first, each after those to which it refers, since the
  -- values of the known ones are used in the code that refers to them (see
  -- `knownValue`). A closed term is printed before the first declaration
  -- that refers to it, and after the closed terms to which it refers, from
  -- which the translator classifies it. The declarations to which it refers
  -- are visited at that point. The other declarations are then in the same
  -- order as if their closed terms were part of them. The translator
  -- computes the constants of the unit in an order that depends on the
  -- order of the declarations. The known value of another constant of the
  -- module is used in the declarations lowered after that constant.
  --
  -- The closed terms that Lean moved out of a `main` that runs once stay in
  -- `main` (see `mainRunsOnce`). They are in the cache, since Lean makes a
  -- later declaration that contains the same computation refer to the
  -- closed term of `main`. Such a closed term is lowered when a declaration
  -- that refers to it has been visited, and is printed after that
  -- declaration. The declaration therefore does not use its known value,
  -- and the translator does not find it when it classifies a closed term
  -- that refers to it, which it then computes at its first use. The other
  -- closed terms of `main` are not exported.
  let inMain ← mainRunsOnce
  let mut closed := (← cacheClosedTerms all).filter fun n =>
    !(inMain && n.getPrefix == `main)
  -- The types of the constructor indices. The rerun that gives them is
  -- only needed for a module that computes such an index, or that refers to
  -- a lifted function that may compute one: one of the module that does, or
  -- any one of another module.
  let stored ← all.filterMapM fun n => getMonoDecl? n
  let foreign : NameSet := stored.foldl (init := {}) fun foreign d =>
    foldDecl d foreign fun foreign l =>
      match l.value with
      | .const n .. =>
        if Rerun.isLifted env n && env.getModuleIdxFor? n != some modIdx then
          foreign.insert n
        else foreign
      | _ => foreign
  let (needed, _) := Rerun.needingTypes env foreign stored
  let table ← if needed.isEmpty then pure {} else trackedDecls
  -- The functions that the rerun lifted out of the declarations that are
  -- exported from it. Lean's `toImpure` and `explicitBoxing` passes need
  -- the signature of every function that the code calls.
  let mut lifted : NameMap (Decl .pure) := {}
  for d in stored do
    let some (.rerun _ new _) := table.find? d.name | continue
    for l in new do
      if lifted.contains l.name then continue
      -- The rerun chose a name that no declaration has (see
      -- `rerunModule`). The export fails if one has it all the same.
      if env.contains l.name || (← getMonoDecl? l.name).isSome then
        throwError "the function {l.name}, which the exporter creates, has \
          the name of a declaration that exists"
      lifted := lifted.insert l.name l
      let lower : CompilerM (Array (Decl .impure)) := do
        withPhase .mono (toImpure.run #[← l.internalize])
      for l' in ← inDecl modName l.name <| lower.run (phase := .mono) do
        modifyEnv (impureSigExt.addEntry · l'.toSignature)
  -- A stored closed term that no exported code uses is not exported: one
  -- whose computation the code of the rerun does not have (see
  -- `unusedClosedTerms`), and one that refers to a function that is not
  -- exported (see `Tracked.unused`) or to such a closed term.
  let mut dropped ← unusedClosedTerms table stored (lifted.toArray.map (·.2))
  let mut changed := true
  while changed do
    changed := false
    for n in closed do
      if dropped.contains n then continue
      let some d ← getMonoDecl? n | continue
      let isDropped (m : Name) :=
        dropped.contains m || table.find? m matches some .unused
      if Rerun.refersTo isDropped d then
        dropped := dropped.insert n
        changed := true
  closed := closed.filter (!dropped.contains ·)
  let partners := liftedPartners table stored
  let closedTypes ← closedTermTypes partners <|
    (stored.filterMap fun d =>
      match table.find? d.name with
      | some (.decl tracked) | some (.rerun tracked ..) => some tracked
      | _ => none) ++ lifted.toArray.map (·.2)
  let mut pending : PendingClosedTerms := {}
  let mut vals := #[]
  let mut entry : Option String := none
  let mut todo := own.reverse ++ actions.reverse ++ roots.reverse.map (·.decl)
  if notCompiled then (closed, todo) := (#[], #[])
  let mut done : NameSet := {}
  let mut used : NameSet := {}
  let mut inductives : NameSet := {}
  let mut knownConsts : NameMap Known := {}
  let mut imported : Option (Std.HashSet Nat) := none
  while !closed.isEmpty || !todo.isEmpty || !pending.isEmpty do
    if closed.isEmpty && todo.isEmpty then
      -- Closed terms to which no declaration printed after them refers.
      let names := pending.toArray.map (·.1)
      (pending, todo) ← printClosedTerms h names pending
      continue
    let n := if closed.isEmpty then todo.back! else closed.back!
    if closed.isEmpty then todo := todo.pop else closed := closed.pop
    if done.contains n then continue
    -- Every declaration of the module and every declaration to which its
    -- code refers is visited here. A boxed version is found through the
    -- declaration of which it is the boxed version.
    checkOneDeclaration modName n
    checkOneDeclaration modName (baseName env n)
    if let some unit ← importedFrom? modIdx n then
      if let some idx := env.getModuleIdxFor? n then
        used := used.insert env.header.moduleNames[idx]!
      done := done.insert n
      match ← (importDecl n unit).run' {} with
      | some s => h.putStr s.render
      | none => h.putStr (Sexp.form "missing" #[.name n]).render
      continue
    let n := baseName env n
    if done.contains n then continue
    let d? ← match lifted.find? n with
      | some l => pure (some l)
      | none => getMonoDecl? n
    if let some { value := .code c, .. } := d? then
      let earlier := (closedTerms env c).filter (!done.contains ·)
      if isClosedTerm env n && !earlier.isEmpty then
        closed := closed.push n ++ earlier
        continue
    done := done.insert n
    match d? with
    | some d =>
      let some d ← inDecl modName d.name <|
          withIndexTypes table closedTypes d
        | continue
      let ((ds, once), state) ← inDecl modName d.name <|
        (lower d).run
          { inductives, knownConsts, closedTerms := closedTypes, partners }
      -- The lowering creates declarations beside `d`: its boxed version
      -- and its boxed constants, under names that Lean derives from the
      -- name of `d`. The lowered code refers to them by name, and to the
      -- boxed versions of other declarations. A declaration that has such
      -- a name already would be taken for the one that is created, so the
      -- export fails: where a created declaration has the name of a
      -- constant, of a declaration that Lean's compiler stored, or of a
      -- declaration that was created before, and where the code refers to
      -- a name `f._boxed` that such a declaration has while `f` has a
      -- boxed version. The name then stands for two declarations.
      let isDeclared (m : Name) : CoreM Bool :=
        return env.contains m || lifted.contains m
          || (← getMonoDecl? m).isSome
      -- The condition of Lean's `requiresBoxedVersion`, which is private
      -- to `ExplicitBoxing`.
      let hasBoxedVersion (f : Name) : CoreM Bool := do
        let some sig ← getImpureSignature? f | return false
        let isScalar := ImpureType.Lean.Expr.isScalar
        return (sig.params.size > 0
            && (isScalar sig.type || isExtern env sig.name
              || sig.params.any fun p =>
                isScalar p.type || p.borrow || p.type.isVoid))
          || sig.params.size > closureMaxArgs
      for d' in ds do
        if d'.name != d.name then
          if done.contains d'.name || (← isDeclared d'.name) then
            discard <| inDecl modName d.name <| (throwError
              "the exporter creates a declaration named {d'.name} for \
              this one, and another declaration has that name" : CoreM Unit)
        let .code c := d'.value | continue
        for m in deps c #[] do
          let .str f "_boxed" := m | continue
          if (← isDeclared m) && (← hasBoxedVersion f) then
            discard <| inDecl modName d.name <| (throwError
              "the code refers to {m}, which is the name of a declaration \
              and of the boxed version of {f}" : CoreM Unit)
      let mut state := state
      let mut text := ""
      let mut refs := #[]
      for d' in ds do
        let mut target := none
        if d'.value matches .extern .. then
          let closure :=
            imported.getD (addImports env (withMeta := true) modIdx {})
          imported := some closure
          target ← exportTarget? modIdx closure d'
        let root := types.get? d'.name
        let (s, state') ← inDecl modName d'.name <|
          (decl root.isSome d' target (once.contains d'.name)).run state
        state := state'
        done := done.insert d'.name
        text := (s.renderTo text).push '\n'
        if let some root := root then
          let ty := valTy root.ty d'
          vals := vals.push (root.name, root.binders, ty)
          if root.name == `main then entry := some (entryPoint ty)
        match ← if d'.params.isEmpty then initFn? d'.name else pure none with
        | some f => refs := refs.push f
        | none =>
          match d'.value, target with
          | .code c, _ => refs := deps c refs
          | .extern .., some f => refs := refs.push f
          | .extern .., none => pure ()
      if isClosedTerm env n then
        pending := pending.insert n (text, refs)
      else
        let (rest, earlier) ← printClosedTerms h refs pending
        pending := rest
        h.putStr text
        todo := todo ++ earlier ++ refs
      inductives := state.inductives
      knownConsts := state.knownConsts
    | none => h.putStr (Sexp.form "missing" #[.name n]).render
  -- An action is presented as a constant holding its (unit) result.
  for n in actions do
    let loc ← declLoc n
    h.putStr (Sexp.block #[.atom "decl", .name (runName env n), .atom "dep",
        .packed #[], .str "tobj", loc, .atom "default"]
      #[.form "init" #[.name n]]).render
  let order := initialisers.map fun (n, isAction) =>
    Sexp.name (if isAction then runName env n else n)
  for typeName in inductives.toArray.qsort Name.lt do
    let decl? ← try inductiveDecl typeName catch e =>
      throwError "module {modName}: {e.toMessageData}"
    if let some decl := decl? then h.putStr decl.render
  -- An empty order is written `(init-order )`, with a space.
  let order := if order.isEmpty then #[.atom ""] else order
  h.putStr (Sexp.form "init-order" order).render
  h.flush
  let description := describeInterface modName mliState vals
  -- The driver relies on this file alone to decide how to run `main`. The
  -- file contains `none` for a module that does not declare `main`.
  IO.FS.writeFile (out.withExtension "lean-main") (entry.getD "none" ++ "\n")
  for idx in mliState.foreignModules do
    used := used.insert env.header.moduleNames[idx]!
  let first := (← initImports modIdx).map fun idx =>
    env.header.moduleNames[idx]!
  return (first ++ used.toArray.filter (!first.contains ·), description)

/-- Checks that the rerun of Lean's mono passes gives a type to every
constructor index that the export of the loaded modules would lower (see
Rerun.lean), without exporting anything. Prints the declarations for which
it does not, each with the cause, then the numbers of declarations that need
types and of indices. With `verbose`, also prints the types found for each
declaration. Returns whether every index has a type. -/
def checkIndexTypes (verbose : Bool) : ExportM Bool := do
  let env ← getEnv
  let table ← trackedDecls
  let mut decls := 0
  let mut indices := 0
  let mut refused := 0
  let mut reruns := 0
  let names := env.header.moduleNames
  for modName in names, modIdx in [0:names.size] do
    let names := (monoExt.getModuleIREntries env modIdx
      ++ monoExt.getModuleEntries env modIdx).map (·.name)
    let stored ← names.filterMapM fun n => getMonoDecl? n
    let tracked := stored.flatMap fun d =>
      match table.find? d.name with
      | some (.decl tracked) => #[tracked]
      | some (.rerun tracked lifted _) => #[tracked] ++ lifted
      | _ => #[]
    if !stored.any Rerun.hasIndex && tracked.isEmpty then continue
    discard <| cacheClosedTerms names
    let closedTerms ←
      closedTermTypes (liftedPartners table stored) tracked
    let lifted := stored.flatMap fun d =>
      match table.find? d.name with
      | some (.rerun _ lifted _) => lifted
      | _ => #[]
    let unused ← unusedClosedTerms table stored lifted
    let mut seen : NameSet := {}
    for d in stored do
      if seen.contains d.name || unused.contains d.name then continue
      seen := seen.insert d.name
      let outcome :=
        if isClosedTerm env d.name then
          (closedTerms.find? d.name).map fun
            | .ok tracked => Tracked.decl tracked
            | .error cause => Tracked.refused cause
        else table.find? d.name
      let exported :=
        match outcome with
        | some (.decl tracked) => #[tracked]
        | some (.rerun tracked lifted _) => #[tracked] ++ lifted
        | _ => #[]
      let types := exported.flatMap fun d =>
        foldDecl d #[] fun types l =>
          match Rerun.indexTypeOf? l.value with
          | some typeName => types.push typeName
          | none => types
      match outcome with
      | some (.decl _) | some (.rerun ..) =>
        if types.isEmpty then continue
        decls := decls + 1
        indices := indices + types.size
        if outcome matches some (.rerun ..) then
          reruns := reruns + 1
          IO.println s!"{modName}: {d.name}: exported from the rerun, \
            since Lean's code, or a lifted function that it shares with \
            another declaration, takes the index of two types at one call"
        if verbose then IO.println s!"{modName}: {d.name}: {types}"
      | some .unused => pure ()
      | some (.refused cause) =>
        refused := refused + 1
        IO.println s!"REJECTED {modName}: {d.name}: {cause}"
      | none =>
        -- The export leaves the closed terms of `main` in `main`, and does
        -- not lower one to which no other declaration refers (see
        -- `exportModule`). Such a closed term needs no types.
        let unusedOfMain := isClosedTerm env d.name && d.name.getPrefix == `main
        if Rerun.hasIndex d && !unusedOfMain then
          refused := refused + 1
          IO.println s!"REJECTED {modName}: {d.name}: the declaration \
            computes a constructor index that no declaration uses"
  IO.println s!"declarations with a constructor index: {decls}; \
    constructor indices: {indices}; declarations exported from the rerun: \
    {reruns}; declarations rejected: {refused}"
  return refused == 0

/-- The names of modules, one to a line. -/
def moduleLines (modules : Array Name) : String :=
  "\n".intercalate (modules.map toString).toList ++ "\n"

/-- Writes the names of modules to a file, one to a line. -/
def writeModules (file : System.FilePath) (modules : Array Name) : IO Unit :=
  IO.FS.writeFile file (moduleLines modules)

/-- Writes the modules returned by `exportModule`, one to a line, then the
description of the interface of the unit. The file has sections after the
modules, each of which is a list that starts with the name of the section.
The description is the section `interface`. -/
def writeDeps (file : System.FilePath) (used : Array Name)
    (description : String) : IO Unit :=
  IO.FS.writeFile file (moduleLines used ++ description)

/-- The modules that `writeDeps` wrote to a file. The sections of the file
start at the first line that begins with a parenthesis. -/
def readDeps (file : System.FilePath) : IO (Array Name) := do
  let lines := (← IO.FS.lines file).takeWhile (!·.startsWith "(")
  return lines.map String.toName

end LcnfExport
