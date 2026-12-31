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

import LcnfExport.Basic
import LcnfExport.InitOrderExceptions
import Lean

/-!
The order in which Lean runs the initialisers of a module and of the
modules that it imports.
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- Whether a module has declarations made with `initialize` or
`builtin_initialize`. -/
def hasInitialisers (env : Environment) (modIdx : ModuleIdx) : Bool :=
  !(builtinInitAttr.ext.getModuleEntries env modIdx).isEmpty
    || !(regularInitAttr.ext.getModuleEntries env modIdx).isEmpty

/-- Whether the file of a module starts with `module`. -/
def isUnderModule (env : Environment) (modIdx : ModuleIdx) : Bool :=
  (env.header.moduleData[modIdx.toNat]?.map (·.isModule)).getD false

/-- What the environment of a module records about the place of one of its
initialisers. -/
structure InitEvidence where
  /-- The initialiser: the constant, or the action. -/
  decl : Name
  /-- The line and column of the declaration, if it is one of the module. For
  an action that Lean derived from a declaration (such as the action
  registering the documentation of a `builtin_initialize`), this is the
  position of that declaration. -/
  position? : Option (Nat × Nat)
  /-- Whether the position is that of another declaration. -/
  derived : Bool
  deriving Inhabited

/-- The position of the nearest declaration of the module `modIdx` whose
name is `n` or a prefix of `n`, and whether it is a strict prefix. Lean
gives a private name to an action that it derives from a public
declaration. -/
partial def initPosition (modIdx : ModuleIdx) (n : Name)
    (derived : Bool := false) : CoreM (Option (Nat × Nat) × Bool) := do
  if n.isAnonymous then return (none, derived)
  for declared in [n, privateToUserName n] do
    let some ranges ← findDeclarationRanges? declared | continue
    -- A declaration of another module can have the name of a prefix.
    if (← getEnv).getModuleIdxFor? declared != some modIdx then
      return (none, derived)
    return (some (ranges.range.pos.line, ranges.range.pos.column), derived)
  initPosition modIdx (parentName n) true

/-- The evidence for the initialiser `n`. -/
def initEvidence (modIdx : ModuleIdx) (n : Name) : CoreM InitEvidence := do
  let (position?, derived) ← initPosition modIdx n
  return { decl := n, position?, derived }

/-- Whether the declaration of `a` is before that of `b` in the source, if
both have positions and these differ. Lean elaborates the commands of a
module in the order of the source, and compiles a declaration while it
elaborates the command that declares it. The positions do not give the
order of compilation of two declarations of one command, which can
elaborate several commands in any order (a macro can expand to its arguments
in another order), and the environment does not record which declarations
one command made. -/
def InitEvidence.before? (a b : InitEvidence) : Option Bool :=
  match a.position?, b.position? with
  | some p, some q =>
    if p == q then none else some (p.1 < q.1 || (p.1 == q.1 && p.2 < q.2))
  | _, _ => none

/-- A description of an initialiser for a message. -/
def InitEvidence.describe (e : InitEvidence) : String :=
  let name := toString (privateToUserName e.decl.eraseMacroScopes)
  match e.position? with
  | some (line, column) =>
    let of := if e.derived then "of the declaration " else ""
    s!"{name} ({of}at line {line}, column {column})"
  | none => name

/-- The declarations made by `initialize` and `builtin_initialize` in a
module, in the order in which Lean runs them. These are constants, and
actions run only for their effects (marked `true`).

In a module under `module`, an action (with no constant) marked `meta` is
omitted. Lean runs such an action when compiling the modules that import
this one, but the program that Lean builds from a module under `module` does
not run it, as for a module imported with `meta import` (see `initImports`).
A constant declared by a `meta` `initialize` is kept, since code of the unit
may use it. A program compiled by OxCaml computes it, whereas native Lean
does not (this difference is listed in the documentation).

In a module that is not under `module`, an initialiser marked `meta` is kept
like any other. The initialisation function that Lean emits for such a module
runs every initialiser of the module (`emitInitFn` with the phases `.all` in
Lean's `EmitC.lean`), and only a module that is not under `module` either can
import the module, so every program that contains the module runs that
function.

Lean runs the initialisers of a module in the order in which it compiled
their declarations. It does not store that order. It stores the declarations
of each of the two kinds in the order in which they were given the attribute
`[init]` or `[builtin_init]`, and the position of each declaration.

Lean gives a declaration the attributes of its declaration after it has
checked the declaration, and then compiles it. The stored order of a kind is
therefore the order of compilation, with two exceptions. The first is an
attribute that is added after the declaration (with the command
`attribute`). The stored order is used, and the module is rejected if the
positions of two declarations of the kind contradict it. The positions are
not compared for an action that Lean derived from a declaration, which Lean
compiles when it gives it the attribute. The second exception is a group of
declarations that refer to each other (in a `mutual` block, or among the
`where` and `let rec` definitions of one declaration). Lean checks such a
group as one declaration, gives the attributes, and then compiles the group
together, in an order that it does not store. Each declaration of the
environment lists the declarations of its group, and the module is rejected
if two initialisers are in one group.

Under the internal option `compiler.postponeCompile`, Lean gives a
declaration its attributes and compiles it later: when it compiles a
declaration that refers to it, or in another process. Lean stores the
declarations whose compilation it postponed, and not when it compiled them.
A module with several initialisers is rejected if the compilation of one of
them was postponed.

Nothing that Lean stores orders an initialiser of one kind and one of the
other with certainty (see `InitEvidence.before?`). A module that has both
kinds is rejected. The modules of Lean's libraries listed in
`initOrderExceptions` have both, and the two kinds are merged by position
for them. Without `useExceptions`, these modules are rejected too. -/
def initialisers (modIdx : ModuleIdx) (useExceptions : Bool := true) :
    CoreM (Array (Name × Bool)) := do
  let env ← getEnv
  let underModule := isUnderModule env modIdx
  -- A declaration that is given the attribute twice has two entries. Lean
  -- runs it once, where it compiled the declaration.
  let entries (attr : ParametricAttribute Name) :=
    (attr.ext.getModuleEntries env modIdx).foldl (init := #[])
      fun entries (n, f) =>
        if (underModule && f.isAnonymous && isMarkedMeta env n)
            || entries.any (·.1 == n) then entries
        else entries.push (n, f)
  -- Lean runs the initialisers among the declarations that it compiled. It
  -- compiles no code for a declaration that is also marked
  -- `[implemented_by]`, and does not run such an initialiser.
  let compiled (entries : Array (Name × Name)) :=
    entries.filterM fun (n, _) => return (← getMonoDecl? n).isSome
  let builtin ← compiled (entries builtinInitAttr)
  let regular ← compiled <| (entries regularInitAttr).filter fun (n, _) =>
    !builtin.any (·.1 == n)
  let kinds (ns : Array (Name × Name)) :=
    ns.map fun (n, f) => (n, f.isAnonymous)
  if builtin.size + regular.size < 2 then return kinds (builtin ++ regular)
  let evidence (ns : Array (Name × Name)) :=
    ns.mapM fun (n, _) => initEvidence modIdx n
  let builtinAt ← evidence builtin
  let regularAt ← evidence regular
  let modName := env.header.moduleNames[modIdx]!
  let reject (a b : InitEvidence) (cause : String) : CoreM Unit :=
    throwError "module {modName}: cannot determine the order in which Lean \
      runs the initialisers {a.describe} and {b.describe}: {cause}"
  let postponed := postponedCompileDeclsExt.getModuleEntries env modIdx
  for e in builtinAt ++ regularAt do
    if postponed.any (·.declNames.contains e.decl) then
      throwError "module {modName}: cannot determine the order in which \
        Lean runs the initialiser {e.describe} and the other initialisers \
        of the module: Lean postponed the compilation of its declaration \
        (the internal option compiler.postponeCompile), and runs \
        initialisers in the order in which it compiled them, which it does \
        not store. Remove the option."
  let inOneGroup (a b : Name) :=
    match env.find? a with
    | some info => info.all.contains b
    | none => false
  for stored in [builtinAt, regularAt] do
    for a in stored, i in [0:stored.size] do
      for b in stored[i + 1:] do
        if inOneGroup a.decl b.decl || inOneGroup b.decl a.decl then
          reject a b "Lean declared the two as one group of declarations \
            that refer to each other (in a mutual block, or among the \
            where or let rec definitions of one declaration). It compiles \
            such a group together, in an order that it does not store. \
            Declare each initialiser in a command of its own, and let it \
            call the functions that refer to each other."
        if !a.derived && !b.derived && a.before? b == some false then
          reject a b "Lean gave the first its attribute before the \
            second, but the second is declared first. Lean runs \
            initialisers in the order in which it compiled them, which \
            these two facts leave uncertain. They disagree when an \
            attribute command gives [init] after the declaration, when a \
            macro declares initialisers in another order than that of the \
            source, and for the declarations of a mutual block or of a \
            where clause, which Lean compiles in the order of their \
            dependencies. Declare each initialiser in a command of its \
            own, with its attribute, in the order in which the \
            initialisers must run."
  if builtin.isEmpty || regular.isEmpty then return kinds (builtin ++ regular)
  if !(useExceptions && initOrderExceptions.any (·.1 == modName)) then
    reject builtinAt[0]! regularAt[0]! "the first has the attribute \
      [builtin_init] (builtin_initialize gives it) and the second has the \
      attribute [init] (initialize gives it). Lean does not record the \
      order in which it compiled two such initialisers. Declare the \
      initialisers of each of the two kinds in a module of their own."
  -- A module of `initOrderExceptions`: the two stored orders are merged by
  -- position.
  let unordered := "the module is listed in initOrderExceptions, but the \
    positions of these two do not give an order that agrees with the \
    stored orders"
  let mut out := #[]
  -- For each builtin initialiser, the number of regular ones before it.
  let mut ranks := #[]
  let mut i := 0
  let mut j := 0
  while i < builtin.size || j < regular.size do
    let builtinFirst ←
      if i == builtin.size then pure false
      else if j == regular.size then pure true
      else match builtinAt[i]!.before? regularAt[j]! with
        | some first => pure first
        | none =>
          reject builtinAt[i]! regularAt[j]! unordered
          pure true
    if builtinFirst then
      out := out.push builtin[i]!
      ranks := ranks.push j
      i := i + 1
    else
      out := out.push regular[j]!
      j := j + 1
  -- The positions must agree with the result for every pair of initialisers
  -- of different kinds, not only for the pairs that the merge compared.
  for a in builtinAt, rank in ranks do
    for b in regularAt, k in [0:regularAt.size] do
      if a.before? b != some (decide (rank ≤ k)) then reject a b unordered
  return kinds out

/-- The modules with initialisers imported by a module, in the order of the
imports, which is the order in which Lean initialises them. An imported module
without initialisers is replaced by the result of this function for it.
Every module whose initialisers Lean runs before those of `modIdx` is
therefore either listed or reachable from a listed module.

A module imported with `meta import` is omitted. The program that Lean builds
from a module (under `module`) initialises such a module only if it is also
imported at run time. (Lean also initialises it when the program's own module
is not under `module`, but a unit cannot depend on that.) -/
partial def initImports (modIdx : ModuleIdx) : ExportM (Array ModuleIdx) := do
  if let some found := (← get).initImports[modIdx.toNat]? then return found
  let env ← getEnv
  let mut out : Array ModuleIdx := #[]
  for i in moduleImports env modIdx do
    if i.isMeta then continue
    let some idx := env.getModuleIdx? i.module | continue
    let found ←
      if hasInitialisers env idx then pure #[idx] else initImports idx
    for idx in found do
      if !out.contains idx then out := out.push idx
  modify fun s =>
    { s with initImports := s.initImports.insert modIdx.toNat out }
  return out

end LcnfExport
