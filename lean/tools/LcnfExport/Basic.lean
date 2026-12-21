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

import LcnfExport.KnownValues
import Lean

/-!
The state of the export of a module and of a run of the exporter, and the
imports of modules.
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- The types of the arguments that the code passes for the parameters of a
join point or of a function, at the jumps or calls recorded so far: for each
parameter, the type in the mono code and the type in the Lean program. A type
is `none` if the jumps or calls pass values of different types, or a value
whose type is not known. A call with fewer arguments than the function has
parameters leaves the other parameters without types. -/
abbrev ArgTypes := Array (Option Expr × Option Expr)

structure State where
  fvars : Std.HashMap FVarId Nat := {}
  /-- The variables bound to known values, recorded from the mono code. -/
  known : Std.HashMap FVarId Known := {}
  /-- The closed terms, among those moved out of the declarations printed so
  far, whose values are known. -/
  knownConsts : NameMap Known := {}
  /-- The types matched on, indexed by scrutinee, recorded from the mono
  code. -/
  casesTypes : Std.HashMap FVarId Name := {}
  /-- The types of the arguments of `getObjTagNat`, indexed by the variable
  bound to the result, recorded from the mono code (see `ctorIdxType?`). -/
  ctorIdxTypes : Std.HashMap FVarId Name := {}
  /-- The types of the arguments of the jumps to each join point, recorded
  from the mono code when the types of the Lean program are consulted (see
  `addArgTypes`). -/
  jumps : Std.HashMap FVarId ArgTypes := {}
  /-- The types of the arguments of the calls, in the declarations of the
  module, of each function that Lean's compiler created for the module, or
  `none` if they have not been recorded (see `recordCalls`). -/
  calls : Option (NameMap ArgTypes) := none
  /-- Whether `collect` records `calls`. -/
  recordsCalls : Bool := false
  /-- The functions that map an array whose code is being examined, innermost
  first (see `isArrayMap` and `mappedArrayType?`). -/
  mapping : List Name := []
  /-- In the code of the first function of `mapping`, the type of the element
  that each call of `Array.uset` stores, indexed by the variable bound to
  the result of the call. -/
  stored : Std.HashMap FVarId ArgTypes := {}
  /-- The type of the elements stored in the arrays that the first function
  of `mapping` passes to itself, at the calls recorded so far. -/
  replaced : Option ArgTypes := none
  /-- The inductive types mentioned by the code printed so far. -/
  inductives : NameSet := {}

abbrev M := StateRefT State CoreM

/-- The data computed once for all the modules exported by one run. -/
structure Shared where
  /-- See `initImports`. -/
  initImports : Std.HashMap Nat (Array ModuleIdx) := {}
  /-- The Lean declarations marked `@[export name]`, indexed by that name. The
  entry is `none` for a name under which more than one declaration is
  exported. Computed when first needed. -/
  exported : Option (Std.HashMap String (Option Name)) := none

abbrev ExportM := StateRefT Shared CoreM

/-- The modules that a module imports directly, as named in its header. -/
def moduleImports (env : Environment) (modIdx : ModuleIdx) : Array Import :=
  (env.header.moduleData[modIdx.toNat]?.map (·.imports)).getD #[]

/-- Adds to `seen` a module and the modules that it imports, directly or
indirectly. Modules imported with `meta import` are followed only if
`withMeta` holds. -/
partial def addImports (env : Environment) (withMeta : Bool)
    (modIdx : ModuleIdx) (seen : Std.HashSet Nat) : Std.HashSet Nat :=
  if seen.contains modIdx.toNat then seen
  else
    (moduleImports env modIdx).foldl (init := seen.insert modIdx.toNat)
      fun seen i =>
        if i.isMeta && !withMeta then seen
        else
          match env.getModuleIdx? i.module with
          | some idx => addImports env withMeta idx seen
          | none => seen

/-- A name without its last component. The compiler adds suffixes to hygienic
names before their macro scopes. -/
def parentName (n : Name) : Name :=
  if n.hasMacroScopes then
    let view := extractMacroScopes n
    if view.name.isAnonymous then .anonymous
    else { view with name := view.name.getPrefix }.review
  else n.getPrefix

end LcnfExport
