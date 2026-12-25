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
The casts of Lean's libraries that the check of casts does not reject.

The check (see Casts.lean) rejects a declaration that casts a value between
two types that OxCaml does not represent in the same way, or that the check
cannot compare. A few declarations of Lean's libraries contain such a cast.
The two tables of this file name them, by module and by declaration. A
rejected cast in a declaration of Lean's libraries that is in neither table
is an error when the library is made.

The last section is a rule, not a table: it accepts the casts that Lean
generates for a type with computed fields, in a module of the user as in a
module of Lean's libraries.

An entry applies to its declaration and to the declarations that Lean
creates for it. It applies only while its own module of Lean's libraries is
compiled, so a module of the user cannot use it. An entry whose declaration
no longer contains a rejected cast is an error when the module is compiled,
so that the tables follow Lean.
-/

open Lean

namespace LcnfExport

/-- The declarations whose cast is harmless. There are two kinds of reason:
the value is never read at the new type, or the value is the one that the
same code builds at the new type. The only effect of an entry is that the
error is not raised for the declaration: the cast is compiled as it is
written.

Before adding an entry, read the code that uses the result of the cast. The
comment above the entry must give the two types of the cast and the use of
the value, and show that this backend never reads, at the new type, a value
that was built at a type with another representation. -/
def harmlessCasts : List (Name × Name) :=
  [-- From `Unit × Unit` to `Expr`. The pair fills the keys of an empty
   -- cache of expressions. `replaceUnsafeM` only takes the address of a
   -- key (`ptrAddrUnsafe`), to compare it with the address of an
   -- expression, and `cache` replaces the key by an expression. Neither
   -- matches on a key.
   (`Lean.Util.ReplaceLevel, `Lean.Expr.ReplaceLevelImpl.initCache),
   -- From `Unit × Unit` to `Expr`, for the same kind of cache. `visited`
   -- only takes the address of a key, and replaces the key by an
   -- expression.
   (`Lean.Util.ForEachExprWhere, `Lean.ForEachExprWhere.initCache),
   -- From `Unit` to the type `α` of the elements of an array. The unit
   -- replaces the element at one index while the function `f` is applied
   -- to that element. `modifyMUnsafe` then stores the result of `f` at
   -- the same index. The array that contains the unit is neither passed
   -- to `f` nor returned.
   (`Init.Data.Array.Basic, `Array.modifyMUnsafe),
   -- From `m (Array PNonScalar)` to `m (Array β)`, for the monad `m` of
   -- the function that is mapped, which is a type variable. The value is
   -- built by `pure` and `bind` of the monad at the type
   -- `Array PNonScalar`. Lean erases the type argument of `pure` and of
   -- `bind`, so their compiled code cannot depend on it, and the value is
   -- the one that the same code builds at `Array β`. The array in it
   -- holds the results of the function, which have the type `β`. The
   -- check cannot make this argument for a type variable.
   (`Init.Data.Array.Basic, `Array.mapMUnsafe),
   -- The same cast as in `Array.mapMUnsafe`, for the same reason.
   (`Init.Data.Array.Basic, `Array.mapFinIdxMUnsafe),
   -- From `Unit` to the type `α` of the results of a vector of jobs. The
   -- unit fills the vector in which the results are collected.
   -- `collectVector` returns a job whose vector contains the result of a
   -- job at every index. The vectors that still contain a unit belong to
   -- jobs that `collectVector` does not return.
   (`Lake.Build.Job.Monad, `Lake.Job.collectVector),
   -- The entries that follow cast to or from one of four types that hold
   -- the state of an extension of any type: `EnvExtensionState`,
   -- `Command.LinterState`, `Sym.SymExtensionState` and
   -- `Grind.SolverExtensionState`. Each is a component of an opaque
   -- constant, as an opaque type is, but the constant also has a default
   -- value of the type, the unit, which is compiled. Lean code can
   -- therefore build a value of the type without a cast, and the check
   -- does not treat the type as opaque (see `opaque?` in Casts.lean).
   -- The libraries take that default value only where they have failed:
   -- as the result of `panic!`, or of an access outside an array
   -- (`a[i]!`). Lean's own runtime reads the unit at the same type there.
   -- Every other value of these types is the state of an extension. It
   -- is stored by one of these casts, and read by another at the type of
   -- the state of the extension that has the same index.
   --
   -- From the state `σ` of an extension to `EnvExtensionState`. The
   -- state is stored at the index of the extension.
   (`Lean.Environment, `Lean.EnvExtension.setStateImpl),
   -- From `EnvExtensionState` to `σ`. The state is read at the index of
   -- the extension.
   (`Lean.Environment, `Lean.EnvExtension.getStateImpl),
   -- Both casts, around the function that modifies the state at the
   -- index of the extension.
   (`Lean.Environment, `Lean.EnvExtension.modifyStateImpl),
   -- From `EnvExtension σ` to `EnvExtension EnvExtensionState`. The
   -- extension is stored in the table of the extensions. Its fields make
   -- and replay states of type `σ`, which are stored at its index.
   (`Lean.Environment, `Lean.registerEnvExtension),
   -- From `PersistentEnvExtension α β σ` to the same type at the opaque
   -- type of entries and at `EnvExtensionState`. The extension is stored
   -- in the table of the persistent extensions. Its functions are
   -- applied to the entries and to the state of the extension itself.
   (`Lean.Environment, `Lean.registerPersistentEnvExtensionUnsafe),
   -- The same cast for a `ScopedEnvExtension α β σ`, which is stored in
   -- the table of the scoped extensions.
   (`Lean.ScopedEnvExtension, `Lean.registerScopedEnvExtensionUnsafe),
   -- From the state `σ` of a linter and from its result `τ` for the
   -- start of a command to `LinterState`, and back. The functions of the
   -- linter are stored in the table of the linters, and applied to the
   -- states at the index of the linter.
   (`Lean.Elab.Command, `Lean.Elab.Command.registerStatefulLinterImpl),
   -- From `LinterState` to `σ`. The state is read at the index of the
   -- linter.
   (`Lean.Elab.Command, `Lean.Elab.Command.StatefulLinter.prevStateImpl),
   -- From `LinterState` to `τ`. The result for the start of the command
   -- is read at the index of the linter.
   (`Lean.Elab.Command, `Lean.Elab.Command.StatefulLinter.preStateImpl),
   -- From `SymExtension σ` to `SymExtension SymExtensionState`. The
   -- extension is stored in the table of the extensions. Its field
   -- makes a state of type `σ`, which is stored at its index.
   (`Lean.Meta.Sym.SymM, `Lean.Meta.Sym.registerSymExtension),
   -- From `SymExtensionState` to `σ`. The state is read at the index of
   -- the extension.
   (`Lean.Meta.Sym.SymM, `Lean.Meta.Sym.SymExtension.getStateCoreImpl),
   -- Both casts, around the function that modifies the state at the
   -- index of the extension.
   (`Lean.Meta.Sym.SymM, `Lean.Meta.Sym.SymExtension.modifyStateImpl),
   -- From `SolverExtension σ` to
   -- `SolverExtension SolverExtensionState`. The extension is stored in
   -- the table of the extensions. Its fields make and use states of type
   -- `σ`, which are stored at its index.
   (`Lean.Meta.Tactic.Grind.Types, `Lean.Meta.Grind.registerSolverExtension),
   -- From `SolverExtensionState` to `σ`. The state is read at the index
   -- of the extension.
   (`Lean.Meta.Tactic.Grind.Types,
    `Lean.Meta.Grind.SolverExtension.getStateCoreImpl),
   -- Both casts, around the function that modifies the state at the
   -- index of the extension.
   (`Lean.Meta.Tactic.Grind.Types,
    `Lean.Meta.Grind.SolverExtension.modifyStateImpl)]

/-- The declarations whose cast is wrong in this backend. The module of an
entry is not compiled: its unit contains no code, and a declaration of
another module that refers to one of its declarations is rejected. A program
therefore cannot reach the cast.

An entry belongs here, and not in `harmlessCasts`, if any code can read the
value at the new type. -/
def wrongCasts : List (Name × Name) :=
  [-- Between `Nat` or `Int` and `BigNat`, and from `ByteArray` to `Int`.
   -- The module implements the big numbers of Lean's own runtime, in which
   -- a big `Nat` is the byte array of its digits. The OxCaml runtime has
   -- its own big numbers and its own implementation of every primitive
   -- that Lean's libraries call, so every function of the module would
   -- read a big number wrongly, and none is needed.
   (`Init.Data.Nat.BigRuntime, `Lean.Runtime.rt)]

/-! ## Types with computed fields

Lean implements an inductive type `T` that has computed fields
(`@[computed_field]`) by a type `T._impl`, whose constructors with fields
also store the computed fields. Lean generates, for each constructor of `T`,
for `T.casesOn` and for each computed field, an implementation named
`_override` that casts between `T` and `T._impl`. The implementation of
`T.casesOn` also casts the result of each alternative from the type
`motive (C x)` to the type `motive t` of the match.

These casts are harmless. Every value of `T` is built by a constructor of
`T._impl` and every match on `T` is a match on `T._impl`, so no value is
read with the constructors of `T`. A constructor without fields is the same
in both types, so a constructor index is the same at either type. The
value `t` is `C x` in the alternative of `C`, so `motive t` is the type
`motive (C x)` there. -/

/-- Whether Lean generated the implementation of the type `t` with computed
fields. The implementation of `t.casesOn` is then `t.casesOn._override`,
`t._impl` is an inductive type, and the implementation has no position in a
source file. A declaration of that name that the user writes has one. -/
def hasComputedFields (t : Name) : CoreM Bool := do
  let env ← getEnv
  let casesOn := mkCasesOnName t
  let override := casesOn ++ `_override
  if Compiler.getImplementedBy? env casesOn != some override then return false
  let some (.inductInfo _) := env.find? (t ++ `_impl) | return false
  return (← findDeclarationRangesCore? override).isNone

/-- Whether a cast in the declaration `n`, between two types that are
applications of one variable, is the cast of the result of an alternative
in the implementation of `casesOn` for a type with computed fields. -/
def isComputedFieldsCast (n : Name) (src dst : Expr) : CoreM Bool := do
  let .str (.str t "casesOn") "_override" := n | return false
  let motive := src.getAppFn
  if !motive.isFVar || motive != dst.getAppFn then return false
  hasComputedFields t

end LcnfExport
