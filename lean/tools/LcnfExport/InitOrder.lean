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
import Lean

/-!
The order in which Lean runs the initialisers of a module and of the
modules that it imports.
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- The position at which an initialiser is declared in its module. For an
initialiser declared directly, this is the line and column of its
declaration, followed by 0. For one that the compiler derived from a
declaration (such as the action registering the documentation of a
`builtin_initialize`), it is the position of that declaration, followed by
1. -/
partial def initPosition (n : Name) (derived : Nat := 0) :
    CoreM (Nat × Nat × Nat) := do
  if n.isAnonymous then return (0, 0, derived)
  let ranges? ← match ← findDeclarationRanges? n with
    | some ranges => pure (some ranges)
    | none => findDeclarationRanges? (privateToUserName n)
  match ranges? with
  | some ranges =>
    return (ranges.range.pos.line, ranges.range.pos.column, derived)
  | none => initPosition (parentName n) 1

/-- Whether a module has declarations made with `initialize` or
`builtin_initialize`. -/
def hasInitialisers (env : Environment) (modIdx : ModuleIdx) : Bool :=
  !(builtinInitAttr.ext.getModuleEntries env modIdx).isEmpty
    || !(regularInitAttr.ext.getModuleEntries env modIdx).isEmpty

/-- The last macro scope of a name, or 0. Macro scopes are numbered in the
order in which a module is elaborated, and `initialize` gives one to the
action that it declares. -/
def lastMacroScope (n : Name) : Nat :=
  if n.hasMacroScopes then (extractMacroScopes n).scopes.foldl max 0 else 0

/-- The declarations made by `initialize` and `builtin_initialize` in a
module, in the order in which Lean runs them, which is the order of
declaration. These are constants, and actions run only for their effects
(marked `true`). An action (with no constant) marked `meta` is omitted. Lean
runs such an action when compiling the modules that import this one, but the
program that Lean builds from a module under `module` does not run it, as for
a module imported with `meta import` (see `initImports`). A constant declared
by a `meta` `initialize` is kept, since code of the unit may use it. A
program compiled by OxCaml computes it, whereas native Lean does not (this
difference is listed in the documentation).

Lean records the declarations of each of the two kinds in order, and that
order is used here. Source positions would not be sufficient, since several
declarations can come from one line or from one use of a macro. Positions are
only used to interleave the two kinds when a module has both. At a single
position, the macro scopes of the actions are compared, since one use of a
macro can declare both kinds. -/
def initialisers (modIdx : ModuleIdx) : CoreM (Array (Name × Bool)) := do
  let env ← getEnv
  let entries (attr : ParametricAttribute Name) :=
    (attr.ext.getModuleEntries env modIdx).filter fun (n, f) =>
      !(f.isAnonymous && isMarkedMeta env n)
  let builtin := entries builtinInitAttr
  let regular := (entries regularInitAttr).filter fun (n, _) =>
    !builtin.any (·.1 == n)
  let kinds (ns : Array (Name × Name)) :=
    ns.map fun (n, f) => (n, f.isAnonymous)
  if builtin.isEmpty then return kinds regular
  if regular.isEmpty then return kinds builtin
  let position (ns : Array (Name × Name)) :=
    ns.mapM fun (n, f) => do
      let (line, column, derived) ← initPosition n
      return [line, column, derived,
        lastMacroScope (if f.isAnonymous then n else f)]
  let builtinAt ← position builtin
  let regularAt ← position regular
  let rec before : List Nat → List Nat → Bool
    | a :: as, b :: bs => a < b || (a == b && before as bs)
    | _, _ => false
  let mut out := #[]
  let mut i := 0
  let mut j := 0
  while i < builtin.size || j < regular.size do
    if i < builtin.size
        && (j == regular.size || !before regularAt[j]! builtinAt[i]!) then
      out := out.push builtin[i]!
      i := i + 1
    else
      out := out.push regular[j]!
      j := j + 1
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
