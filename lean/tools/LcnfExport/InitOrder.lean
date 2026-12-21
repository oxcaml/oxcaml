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

/-- What the environment of a module records about the moment at which Lean
compiled one of its initialisers. -/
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
  /-- For an initialiser declared with `initialize` or `builtin_initialize`,
  the hygiene context and the macro scope of the action that the command
  declares. Lean creates one context for each command of the module, and
  numbers the macro scopes of a context in the order in which it elaborates
  the commands that the command expands to. -/
  hygiene? : Option (Name × Nat)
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

/-- The evidence for the initialiser `n`, which the function `f` computes
(`f` is anonymous for an action). `initialize` names `initFn`, with macro
scopes, the action that it declares or the function that computes its
constant. -/
def initEvidence (modIdx : ModuleIdx) (n f : Name) : CoreM InitEvidence := do
  let (position?, derived) ← initPosition modIdx n
  let action := if f.isAnonymous then n else f
  let view := extractMacroScopes action
  let hygiene? :=
    match action.hasMacroScopes, view.name, view.scopes with
    | true, .str _ "initFn", [scope] => some (view.imported ++ view.ctx, scope)
    | _, _, _ => none
  return { decl := n, position?, derived, hygiene? }

/-- Whether Lean compiled the initialiser `a` before `b`, where the
environment determines this.

Lean elaborates the commands of a module in the order of the source, and
compiles a declaration while it elaborates the command that declares it.
Two initialisers declared by different commands are therefore compiled in
the order of their positions. One command can elaborate several commands,
in any order (a macro can expand to its arguments in another order). Its
initialisers declared with `initialize` and `builtin_initialize` are
compiled in the order of their macro scopes.

The hygiene contexts of two initialisers declared with `initialize` or
`builtin_initialize` show whether one command declares both. For any other
pair the environment does not record this. The positions of such a pair
are only compared if `byPosition` holds. -/
def InitEvidence.before? (a b : InitEvidence) (byPosition : Bool) :
    Option Bool :=
  let positions :=
    match a.position?, b.position? with
    | some p, some q =>
      if p == q then none else some (p.1 < q.1 || (p.1 == q.1 && p.2 < q.2))
    | _, _ => none
  match a.hygiene?, b.hygiene? with
  | some (context, scope), some (context', scope') =>
    if context != context' then positions
    else if scope == scope' then none
    else some (scope < scope')
  | _, _ => if byPosition then positions else none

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
actions run only for their effects (marked `true`). An action (with no
constant) marked `meta` is omitted. Lean runs such an action when compiling
the modules that import this one, but the program that Lean builds from a
module under `module` does not run it, as for a module imported with
`meta import` (see `initImports`). A constant declared by a `meta`
`initialize` is kept, since code of the unit may use it. A program compiled
by OxCaml computes it, whereas native Lean does not (this difference is
listed in the documentation).

Lean runs the initialisers of a module in the order in which it compiled
their declarations. It does not store that order. It stores the declarations
of each of the two kinds in the order in which they were given the attribute
`[init]` or `[builtin_init]`, and the position of each declaration.

The stored order of a kind is the order of compilation unless an attribute
is added after the declaration (with the command `attribute`). It is used,
and the module is rejected if the positions of two declarations of the kind
contradict it (see `InitEvidence.before?`). The positions are not compared
for an action that Lean derived from a declaration, which Lean compiles
when it gives it the attribute.

Two initialisers of different kinds are ordered if both are declared with
`initialize` or `builtin_initialize` (see `InitEvidence.before?`). The
module is rejected if it has another pair of different kinds, or if the
order of the pairs contradicts the stored orders. The modules of Lean's
libraries listed in `initOrderExceptions` have such pairs, and theirs are
ordered by position. -/
def initialisers (modIdx : ModuleIdx) : CoreM (Array (Name × Bool)) := do
  let env ← getEnv
  -- A declaration that is given the attribute twice has two entries. Lean
  -- runs it once, where it compiled the declaration.
  let entries (attr : ParametricAttribute Name) :=
    (attr.ext.getModuleEntries env modIdx).foldl (init := #[])
      fun entries (n, f) =>
        if (f.isAnonymous && isMarkedMeta env n)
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
    ns.mapM fun (n, f) => initEvidence modIdx n f
  let builtinAt ← evidence builtin
  let regularAt ← evidence regular
  let modName := env.header.moduleNames[modIdx]!
  let byPosition := initOrderExceptions.any (·.1 == modName)
  let unordered := "one has the attribute [builtin_init] and the other \
    [init], and Lean does not record which it compiled first unless both \
    are declared with initialize or builtin_initialize. Declare the \
    initialisers of the module with initialize."
  let reject (a b : InitEvidence) (cause : String) : CoreM Unit :=
    throwError "module {modName}: cannot determine the order in which Lean \
      runs the initialisers {a.describe} and {b.describe}: {cause}"
  for stored in [builtinAt, regularAt] do
    for a in stored, i in [0:stored.size] do
      for b in stored[i + 1:] do
        if !a.derived && !b.derived && a.before? b true == some false then
          reject a b "Lean gave the first its attribute before the \
            second, but the second is declared first. Give the attribute \
            [init] or [builtin_init] in the declaration, and do not let a \
            macro declare initialisers in another order than that of the \
            source."
  let mut out := #[]
  -- For each builtin initialiser, the number of regular ones before it.
  let mut ranks := #[]
  let mut i := 0
  let mut j := 0
  while i < builtin.size || j < regular.size do
    let builtinFirst ←
      if i == builtin.size then pure false
      else if j == regular.size then pure true
      else match builtinAt[i]!.before? regularAt[j]! byPosition with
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
  -- The evidence must agree with the result for every pair of initialisers
  -- of different kinds, not only for the pairs that the merge compared.
  for a in builtinAt, rank in ranks do
    for b in regularAt, k in [0:regularAt.size] do
      match a.before? b byPosition with
      | none => reject a b unordered
      | some first =>
        if first != decide (rank ≤ k) then
          reject a b "their positions and the orders in which Lean gave \
            the attributes [init] and [builtin_init] disagree. Give each \
            attribute in the declaration, and do not let a macro declare \
            initialisers in another order than that of the source."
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
