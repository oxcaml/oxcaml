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

import Lean

/-!
The modules of Lean's libraries that have initialisers of both kinds.

Lean runs the initialisers of a module in the order in which it compiled
their declarations, and does not store that order. The exporter rejects a
module that has an initialiser with `[init]` and one with `[builtin_init]`
(see `initialisers` in InitOrder.lean). For a module of this table, it
merges the stored orders of the two kinds by the positions of the
declarations. For each module, the resulting order was compared with the
order of the calls in the initialisation function of the C code that Lean
generated for the module (the alias `lean-init-order`, in
tests/lcnf/init_order of the tests of the backend).

The table is valid for the version of Lean named in `lean-toolchain`. When
that version changes, build that alias again, and revise the table from what
it reports.

A module of a program can only have the name of a module of this table in a
program that does not contain that module of Lean's libraries.
-/

open Lean

namespace LcnfExport

/-- The modules, each with its initialisers of the two kinds. -/
def initOrderExceptions : List (Name × String) := [
  (`Lean.Meta.CoeAttr,
    "an `initialize`, then a `builtin_initialize`"),
  (`Lean.Elab.Tactic.RCases,
    "the `register_option` of `linter.unusedRCasesPattern`, then the \
     actions of the definitions marked `[builtin_tactic]`"),
  (`Lean.Meta.Tactic.Rfl,
    "the `initialize` of `reflExt`, then a `builtin_initialize` and the \
     action that registers its documentation"),
  (`Lean.Elab.Tactic.Do.ProofMode.Specialize,
    "an `initialize`, then the actions of the definitions marked \
     `[builtin_tactic]`"),
  (`Lean.Elab.Tactic.Do.ProofMode.Cases,
    "an `initialize`, then the action of the definition marked \
     `[builtin_tactic]`"),
  (`Lean.Linter.Extra.UnreachableTactic,
    "a `builtin_initialize`, then the `initialize` of \
     `ignoreTacticKindsRef`, then a `builtin_initialize`")]

end LcnfExport
