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
The state of the export of a module and of a run of the exporter, the imports
of modules, and traversals of the mono code.
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- The outcome of the rerun of Lean's mono passes (see Rerun.lean) for a
stored declaration that needs the types of constructor indices. -/
inductive Tracked where
  /-- The stored declaration, with the type of each constructor index in the
  universe levels of its call of `getObjTagNat`. -/
  | decl (d : Decl .pure)
  /-- Lean's stored code computes the constructor indices of two types with
  one call, so no type is right for it. The declaration is exported from the
  rerun, which keeps the two apart: `d` in place of the stored declaration,
  with the functions `lifted` that the rerun lifted out of it, each after
  those to which it refers and under a name that nothing else uses.
  `partners` contains each of these functions with a stored function that
  Lean's code calls where the code of the rerun calls that function. -/
  | rerun (d : Decl .pure) (lifted : Array (Decl .pure))
      (partners : Array (Name × Name))
  /-- A stored function that Lean lifted out of declarations that are all
  exported from the rerun. Nothing refers to it, and it is not exported. -/
  | unused
  /-- The rerun does not give the types, for the reason `cause`. -/
  | refused (cause : String)

structure State where
  fvars : Std.HashMap FVarId Nat := {}
  /-- The variables bound to known values, recorded from the mono code. -/
  known : Std.HashMap FVarId Known := {}
  /-- The constants, among the declarations without parameters lowered so
  far, whose values are known: closed terms and constants of the program. A
  constant is only recorded if its stored code computes its value (see
  `runsStoredCode`). -/
  knownConsts : NameMap Known := {}
  /-- The types whose constructor indices the calls of `getObjTagNat`
  compute, indexed by the variable bound to the result, recorded from the
  mono code (see Rerun.lean). -/
  ctorIdxTypes : Std.HashMap FVarId Name := {}
  /-- The inductive types mentioned by the code printed so far. -/
  inductives : NameSet := {}
  /-- The closed terms of the module that compute a constructor index, each
  with the types of its indices, or the reason why it has none (see
  `closedTermTypes`). -/
  closedTerms : NameMap (Except String (Decl .pure)) := {}
  /-- The functions that the rerun lifted out of the declarations of the
  module, each with a stored function in whose place it is called (see
  `Tracked.rerun`). -/
  partners : Array (Name × Name) := #[]

abbrev M := StateRefT State CoreM

/-- The state of the search of the check of proofs (see Proofs.lean). -/
structure ProofSearch where
  /-- For the modules examined so far, by index, whether each belongs to
  Lean's libraries. -/
  libraries : Std.HashMap Nat Bool := {}
  /-- For the first components of the names of the modules examined so far,
  whether the modules with each belong to Lean's libraries (see
  `rootOfLibrary`). -/
  libraryRoots : Std.HashMap Name Bool := {}
  /-- The constants that were reached. Each was examined, and nothing was
  found against it. -/
  seen : Std.HashSet Name := {}
  /-- The names of each group of mutually recursive functions that was
  examined, under the first of them (see `inGroupOf`). -/
  groups : Std.HashMap Name (Std.HashSet Name) := {}
  /-- The modules of the program, by index, whose theorems of the form of a
  csimp theorem were examined for a module that imports them. -/
  csimpModules : Std.HashSet Nat := {}

/-- The data computed once for all the modules exported by one run. -/
structure Shared where
  /-- See `initImports`. -/
  initImports : Std.HashMap Nat (Array ModuleIdx) := {}
  /-- The Lean declarations marked `@[export name]`, each with the module
  that declares it, indexed by that name. The entry is `none` for a name
  under which more than one declaration is exported. Computed when first
  needed. -/
  exported : Option (Std.HashMap String (Option (Name × ModuleIdx))) := none
  /-- The names that more than one of the loaded modules can have for a
  compiled declaration (see `inSeveralModules`). Computed when first
  needed. -/
  inSeveral : Option NameSet := none
  /-- The names among them that were searched for in every loaded module,
  and that one module only has for a compiled declaration (see
  `checkOneDeclaration`). -/
  inOneOnly : NameSet := {}
  /-- The stored declarations of the loaded modules that need the types of
  constructor indices, each with the outcome of the rerun of Lean's mono
  passes (see Rerun.lean). Computed when first needed. -/
  tracked : Option (NameMap Tracked) := none
  /-- The declarations that the check of proofs has examined. A declaration
  that several modules use is examined for the first of them only. -/
  proofs : ProofSearch := {}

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

/-- A name without its last component. The compiler adds most suffixes to
hygienic names before their macro scopes (`_boxed` comes after them). -/
def parentName (n : Name) : Name :=
  if n.hasMacroScopes then
    let view := extractMacroScopes n
    if view.name.isAnonymous then .anonymous
    else { view with name := view.name.getPrefix }.review
  else n.getPrefix

/-- Applies `f` to the value of every binding in the code. -/
partial def mapValues (f : LetDecl .pure → LetValue .pure) (c : Code .pure) :
    Code .pure :=
  match c with
  | .let d k => c.updateLet! { d with value := f d } (mapValues f k)
  | .fun d k _ | .jp d k =>
    c.updateFun! (d.updateCore d.type d.params (mapValues f d.value))
      (mapValues f k)
  | .cases cs =>
    c.updateAlts! (cs.alts.mapMono fun alt =>
      alt.updateCode (mapValues f alt.getCode))
  | c => c

/-- Folds `f` over the bindings in the code. -/
partial def foldLets (c : Code .pure) (init : σ) (f : σ → LetDecl .pure → σ) :
    σ :=
  match c with
  | .let d k => foldLets k (f init d) f
  | .fun d k _ | .jp d k => foldLets k (foldLets d.value init f) f
  | .cases cs =>
    cs.alts.foldl (fun acc alt => foldLets alt.getCode acc f) init
  | _ => init

/-- Folds `f` over the bindings in the code of a declaration. -/
def foldDecl (d : Decl .pure) (init : σ) (f : σ → LetDecl .pure → σ) : σ :=
  match d.value with
  | .code c => foldLets c init f
  | .extern .. => init

end LcnfExport
