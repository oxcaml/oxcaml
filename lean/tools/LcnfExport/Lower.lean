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
import LcnfExport.TypeRecovery
import Lean

/-!
The lowering of a mono declaration by Lean's own `toImpure` and
`explicitBoxing` passes.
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
it (see `useClosedTerms`). These are declarations of the module, which are
lowered separately. The closed terms of `main` are the exception, and are
left where the stored code of `main` has them. -/
def lower (d : Decl .pure) : M (Array (Decl .impure) × NameSet) := do
  let env ← getEnv
  let isClosed := isClosedTerm env d.name
  let extract : CompilerM (Decl .pure) := do
    -- The declaration was loaded with the variable identifiers with which it
    -- was compiled, and those created by the passes below could clash with
    -- them.
    let d ← d.internalize
    -- The code stored for a closed term already refers to the closed terms
    -- that Lean moved out of it.
    if isClosed then return d
    -- `main` runs once, so a closed term of `main` is computed once wherever
    -- it stands. Moving it out would only keep its value alive until the
    -- program ends, and some programs build large values there, which the
    -- collector would then traverse at each major collection.
    if d.name == `main then return d
    -- Only `d` itself is known of the declarations that Lean compiled
    -- together, which `ExtractClosed.shouldExtractLetValue` takes into
    -- account. The closed terms stored for the module determine the rest.
    let context := { baseName := d.name, sccDecls := #[d] }
    let value ← (d.value.mapCodeM useClosedTerms).run' {} |>.run context
      |>.run' {}
    let moved :=
      match value with
      | .code c => !(closedTerms env c).isEmpty
      | .extern .. => false
    -- As `Decl.extractClosed` does.
    if moved then Decl.elimDeadVars { d with value } else return d
  let d ← extract.run (phase := .mono)
  if let .code c := d.value then
    let types :=
      d.params.foldl (fun types p => types.insert p.fvarId p.type) {}
    let result ← collect types {} c
    if let (some v, true) := (result, d.params.isEmpty) then
      modify fun s => { s with knownConsts := s.knownConsts.insert d.name v }
  let act : CompilerM (Array (Decl .impure) × NameSet) := do
    let ds ← withPhase .mono (toImpure.run #[d])
    -- Callers decide whether to use the `_boxed` version of a declaration from
    -- its stored signature, which records borrowed parameters. The
    -- declaration is made to agree with that signature, so that the same
    -- boxed versions are generated here.
    let ds ← ds.mapM fun (d : Decl .impure) => do
      match ← getImpureSignature? d.name with
      | some sig =>
        if sig.params.size == d.params.size then
          let params := Array.zipWith
            (fun (p q : Param .impure) => { p with borrow := q.borrow })
            d.params sig.params
          pure { d with params }
        else pure d
      | none => pure d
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
