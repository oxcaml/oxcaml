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

import LcnfExport.Sexp
import Lean

/-!
The OxCaml interface of a Lean module. This file decides what the interface
contains, and LcnfExport.lean writes a description of it beside the module's
code. `ocamlopt` chooses the OxCaml names and writes the interface from the
description (see `describeInterface`).

Lean values are represented as OxCaml would represent values of the
corresponding OxCaml types, so the types of the exported declarations can be
written down for OxCaml clients. Types are translated from the Lean types of
the declarations, following the reductions and erasures performed by the Lean
compiler (`toLCNFType`, `toMonoType` and `toImpureType`). Anything whose
representation is not known to match an OxCaml type becomes `Lean_value.t`,
the type that the runtime gives to a Lean value of any type.

A type variable of an interface stands for a type parameter of a Lean
declaration. Where the translation drops a part of a Lean type that mentions
a type parameter, or turns it into `Lean_value.t`, OxCaml no longer relates
that occurrence of the parameter to the others. A client could then choose a
type for the variable that the value does not have. The translation
therefore records the type variables that it loses in this way (see `lose`).
Such a variable becomes `Lean_value.t` throughout the type of a value, and a
type that loses one of its parameters is declared abstract.

Compiled Lean code relies on what Lean's type checker has established about
the values that it receives. A Lean type is therefore translated to an OxCaml
type other than `Lean_value.t` only where every value that OxCaml code can
supply at the OxCaml type is a value of the Lean type. An inductive type has
an OxCaml type only if all its parameters are types (see
`hasOnlyTypeParams`). It is declared with its constructors only if OxCaml
code may build its values (see `isConstructible` and `dataFields`), and is
abstract otherwise. A function that takes a proof has no OxCaml type, and a
declaration that takes one has no value in the interface (see `toTy` and
`selectRoots`).

Compiled Lean code also relies on the Lean type of a value of type
`Lean_value.t`, which OxCaml does not check: `Fin 3` and `Fin 9` are both
`Lean_value.t`. An interface therefore has this type only where Lean code
supplies the value. Where OxCaml code supplies it, the type is
`Lean_value.unchecked`, of which OxCaml code only obtains a value by an
explicit conversion (see `Ty.describe` and `Ty.settle`).

Compiled Lean code relies in the same way on a function being pure. It may
call the function once where the source calls it twice, and it uses a proof
about the result of one call for the result of another. An OxCaml function
can have effects. A pure function that OxCaml code supplies therefore has
the type `Lean_value.unchecked_pure`, which also requires an explicit
conversion.

Compiled Lean code has no exception handlers. An exception of an OxCaml
function that it calls would abandon it, with a reference still taken or a
`finally` not run. An action that OxCaml code supplies, or a function that
returns an action, such as `α → IO β`, therefore has a type
`Lean_value.actionN`, where `N` is the number of the parameters before the
token (see `Ty.describe`). The conversion to that type returns a function
that ends the program if the function of OxCaml code raises. The conversion
of a pure function returns its argument: a pure function does not raise,
which the conversion asserts with the rest. Every function that OxCaml code
supplies has then been through a conversion. A type that has a field whose
type contains a function type is private.

The choices made here also determine the shape of the unit. The declarations
that have values in the interface are the roots of the unit. The units whose
types the interface names are among the dependencies of the unit. The type of
`main` in the interface determines how a program runs it.

### The description of the interface

The description records what the translation decided: the types that the
interface declares, in order, and the values with their types. It is one
s-expression, with a type or a value to a line:

    (interface MODULE
    (type NAME (PARAMETER ...) KIND) ...
    (value NAME (BINDER ...) TYPE) ...)

    KIND ::= abstract
           | (variant VISIBILITY [unboxed] (CONSTRUCTOR TYPE ...) ...)
           | (record VISIBILITY [unboxed] (FIELD TYPE) ...)
    VISIBILITY ::= public | private
    TYPE ::= (var INDEX) | TAG | (TAG TYPE ...) | (tuple TYPE TYPE ...)
           | (arrow TYPE ... TYPE) | (declared MODULE NAME TYPE ...)

A name is the Lean name of a module, a type, a constructor, a field, a
declaration or a binder, written as in an `.lcnf` file (see `nameText`). The
description contains no OxCaml name. `ocamlopt` derives the OxCaml
identifiers from the Lean names, and knows which identifiers are keywords or
the names of predefined types (see `Lean_interface` in driver/lean).

The types come in the order of their declarations in the interface, where
they form one recursive group. A type that is `unboxed` is a structure that
Lean represents by its only field (see `trivialFields`).

`(var INDEX)` is the type variable of a parameter of the type, or of a
binder of the declaration, counted from zero. The binders of a value are
only listed if its type has a type variable. A tag names a built-in type
(see `Ty.con`). `(declared MODULE NAME ...)` is the type `NAME` that the
interface of `MODULE` declares, applied to its parameters. `arrow` lists the
parameters of a function, then its result.

A value that has no OxCaml type is `object` where Lean code supplies it and
`unchecked` where OxCaml code supplies it. `(unchecked-pure (arrow ...))` is
a pure function that OxCaml code supplies. `(actionN (arrow ...))`, for `N`
from 0 to 15, is an action that OxCaml code supplies, with `N` parameters
before its token (see `Ty.describe`).

`unit` is Lean's `Unit`. `token` is the token of the state of `IO`, in
every position. `erased` is a type or a family of types (see `Ty.describe`).
-/

open Lean Compiler LCNF
open LcnfExport (Sexp)

namespace LcnfInterface

/-- The name of the OxCaml compilation unit for a Lean module. This consists of
the components of the module name separated by double underscores, as Dune
names the modules of a library. For example, `Init.Data.List.Basic` becomes
`Init__Data__List__Basic`. -/
def unitName (modName : Name) : String :=
  ("__".intercalate
    (modName.components.map (·.toString (escape := false)))).capitalize

/-- The module that provides a constant, with its name. -/
def moduleOf? (n : Name) : CoreM (Option (ModuleIdx × Name)) := do
  let env ← getEnv
  let some idx := env.getModuleIdxFor? n | return none
  let some modName := env.header.moduleNames[idx]? | return none
  return some (idx, modName)

/-- The constants that a module declares. -/
def moduleConstants (env : Environment) (modIdx : ModuleIdx) : Array Name :=
  match env.header.moduleData[modIdx.toNat]? with
  | some data => data.constNames
  | none => #[]

/-- The `IO` action that computes the value of a declaration, if the
declaration was made with `initialize`. -/
def initFn? (n : Name) : CoreM (Option Name) := do
  let env ← getEnv
  return getInitFnNameFor? env n <|> getBuiltinInitFnNameFor? env n

/-- OxCaml types, as the description of an interface names them. -/
inductive Ty where
  /-- The type variable of a parameter of the type being declared, or of a
  binder of the declaration, counted from zero. -/
  | var (index : Nat)
  /-- A type of OxCaml or of the runtime, applied to its arguments. `tag`
  names the type in a description (see `constTy` and `scalarTy`, and
  `builtin_type` in driver/lean/lean_interface.ml). A type that has
  arguments is covariant in them, and its values are immutable: `list`,
  `option`, and the arrays, thunks and tasks of `Lean_types`. -/
  | con (tag : String) (args : List Ty)
  /-- A type that the interface of a module declares, applied to its
  arguments. It can be contravariant or invariant in them, as `IO.Ref` is
  (see `Ty.settle`). -/
  | declared (modName typeName : Name) (args : List Ty)
  /-- An unboxed float, the type of a field of type `Float` that is stored
  unboxed. -/
  | unboxedFloat
  | result (ok error : Ty)
  | arrow (dom cod : Ty)
  | tuple (tys : List Ty)
  /-- A type or a family of types, which is erased at run time. OxCaml code
  passes `Lean_value.erased` for it. -/
  | erased
  /-- A proof, which is erased at run time as well. Compiled code relies on
  it, so OxCaml code must not supply one: no type that OxCaml code can
  supply contains this one (see `toTy`), and no description has it (see
  `Ty.describe`). -/
  | proof
  /-- The token of the state of `IO`, as the parameter of an action or as
  the result of a function (see `toTy`). OxCaml code passes
  `Lean_value.token` for it. -/
  | void
  /-- The token of the state of `IO`, as the parameter of a function that
  is not an action (see `toTy`). It is described as `Ty.void` is. It is a
  case of its own so that the function is not an action for `Ty.action?`. -/
  | pureVoid
  | obj
  deriving Inhabited

/-- The parameter types and the result type of a function type. -/
def Ty.spine : Ty → List Ty
  | .arrow a b => a :: b.spine
  | ty => [ty]

/-- The type of the value of an action of `IO`, `BaseIO` or `EIO`. An action
is a function whose own parameter is the token of the state of `IO`.

A function that returns an action once it has its parameters, as `α → IO β`
does, is not an action. For Lean, only the application of the action to the
token is an effect. `f a` is the application of a pure function, which
compiled code shares or repeats, and its result is an action. An OxCaml
function of that type can have an effect when it receives `a`. Where OxCaml
code supplies such a function, its conversion therefore keeps `a` until the
token arrives (see `Ty.describe`).

Every other function type is the type of a pure function:

- A function that takes a type, such as `∀ σ, ST σ α`.
- An action of `ST σ` for a state other than that of `IO`, whose token is a
  `Lean_value.t` (see `toTy`). Pure Lean code can run such an action.
- A function that takes the token of the state of `IO` and does not return
  the result of an action for that state. Its token is `Ty.pureVoid` (see
  `toTy`). -/
def Ty.action? : Ty → Option Ty
  | .arrow .void value => some value
  | _ => none

/-- The leading parameter types of a function type that OxCaml code
supplies, and the rest of the type (see `Ty.describe`). The parameters end
before an action: `α → β → IO γ` has the parameters `α` and `β` and the
rest `IO γ`, and an action has no leading parameter. A parameter of the
type of the token that comes before the action is a parameter like the
others: with `Tok` for the type of the token, `α → Tok → IO γ` has the
parameters `α` and `Tok`.

Where the function returns no action, the parameters also end before a
function of the token of the state of `IO`, where the token is not the
first parameter. `α → Tok → γ` has the parameter `α` and the rest
`Tok → γ`, which `Ty.describe` describes as a pure function of its own. In
the type of a pure function, a token that follows other parameters
therefore always has a conversion of its own. Otherwise the rest is the
result of the function. -/
def Ty.suppliedParts : Ty → List Ty × Ty
  | ty@(.arrow a b) =>
    if ty.action?.isSome then ([], ty)
    else
      let (params, rest) := b.suppliedParts
      if rest.action?.isNone && b matches .arrow .pureVoid _ then ([a], b)
      else (a :: params, rest)
  | ty => ([], ty)

/-- The largest number of parameters before the token that an action which
OxCaml code supplies can have. `Lean_value` has a conversion for each
number up to this one (see `Ty.describe`). -/
def maxActionParams : Nat := 15

/-- The description of a type (see the head of this file).

`supplied` is whether OxCaml code supplies the values of the type to Lean
code, as opposed to Lean code supplying them to OxCaml code. Lean code
supplies the value of a declaration. In a function type, whoever supplies
the function supplies its result, and the other side supplies its argument.
The parts of a tuple, a list, an option, an array, a thunk, a task and a
result of `IO` are supplied as the whole is. A value that has no OxCaml
type is a `Lean_value.t` where Lean code supplies it, and a
`Lean_value.unchecked` where OxCaml code does.

A function that Lean code supplies is an OxCaml function. Every function
that OxCaml code supplies has a conversion. Compiled Lean code has no
exception handlers, so the conversion of an action returns a function that
ends the program if the function of OxCaml code raises.

- A pure function is a `Lean_value.unchecked_pure` (see `Ty.action?`). Its
  conversion returns the function itself, and asserts that it is pure and
  does not raise.
- An action, or a function that returns an action once it has its
  parameters, is a `Lean_value.actionN`, where `N` is the number of the
  parameters before the token (see `Ty.suppliedParts`). The function that
  the conversion returns takes these parameters and the token together.
  No OxCaml code therefore runs where Lean code applies the function to
  the parameters alone, which is pure for Lean. OxCaml code supplies the
  value of the action, which is described on its own. A value that is a
  function then has a conversion of its own, so that `BaseIO (BaseIO Nat)`
  and `Unit → BaseIO Nat` are different types.
- A function with more than `maxActionParams` parameters before the token
  of an action has no conversion. It is a `Lean_value.unchecked`.

The argument of a declared type never contains a `Lean_value.t` or a
function type (see `Ty.settle`), and neither does a field of a type that
OxCaml code can build (see `dataFields`).

`unit` is Lean's `Unit` and nothing else. Compiled Lean code represents
`Unit` by `()`, and an erased value that it creates by a closure that
returns itself when applied. The token that it passes to an action through
a closure is such a value. A value of one of these types must therefore not
reach Lean code that expects a `Unit`, which would store or return it as
one. The values that are erased at run time have types of their own:

- The token of the state of `IO` is `Lean_value.token` in every position:
  the parameter of an action, the parameter of a function that is not an
  action (see `toTy`), and the result of a function. The value
  `Lean_value.token` is `()`, and a token that Lean code supplies can also
  be the closure of an erased value. Compiled code does not read a token,
  and never applies one: the type of the token is not a function type.
- A type or a family of types is `Lean_value.erased`, and nothing else is.
  Lean code can apply a family that OxCaml code supplies, where a function
  that is polymorphic in the type of the family receives it. The value
  `Lean_value.erased` is therefore a closure of the same kind as the
  erased values of Lean code. Every value of the type is such a closure:
  OxCaml code has the value `Lean_value.erased`, and receives from Lean
  code, as the argument of a function that it supplies, an erased value of
  Lean code or a value that OxCaml code passed at this type.
- A proof has no type that OxCaml code can supply. `toTy` and `selectRoots`
  keep proofs out of every description. A proof that remained would be
  described as a value that has no OxCaml type.

No value moves between the first two types, since no Lean type is both
the type of the token and a sort or a family. This is why the token of a
function that is not an action is not a `Lean_value.erased`. Lean code can
pass the result of an action that returns the token to such a function.
That result can be `()`, which would then have the type of a value that
Lean code applies.

A function of the token that is not an action, such as
`ST.Internal.Void IO.RealWorld → Nat`, and an action, such as `BaseIO Nat`,
are one OxCaml type where Lean code supplies them. OxCaml code can then
pass the first, through `Lean_value.action0`, where Lean code expects the
second. Lean code runs it as an action that has no effect, as it runs
`fun w => ⟨f w, w⟩`: the result of an action is represented by its value.
In the other direction OxCaml code names `Lean_value.unchecked_pure`, as
for every pure function that it supplies, and a declared type applied to a
function type is a `Lean_value.t` (see `Ty.settle`). Where the function of
the token follows other parameters, it has a conversion of its own inside
that of the whole function (see `Ty.suppliedParts`). The type inside a
conversion then shows whether its last part is an action, which may have
effects, or a function of the token that must be pure.

None of them is itself the argument of a type, an element or a field (see
`toTy` and `ctorFields`): they occur as a parameter of a function, and the
token also as its result. -/
partial def Ty.describe (ty : Ty) (supplied : Bool := false) : Sexp :=
  let apply (tag : String) (args : List Ty) : Sexp :=
    if args.isEmpty then .atom tag
    else Sexp.form tag (args.toArray.map (·.describe supplied))
  match ty with
  | .var index => Sexp.form "var" #[.num index]
  | .con tag args => apply tag args
  | .declared modName typeName args =>
    Sexp.form "declared"
      (#[.name modName, .name typeName]
        ++ args.toArray.map (·.describe supplied))
  | .unboxedFloat => .atom "unboxed-float"
  | .result ok error => apply "result" [ok, error]
  | .arrow a b =>
    if supplied then
      let (params, rest) := ty.suppliedParts
      let params := params.toArray.map (·.describe false)
      match rest.action? with
      | some value =>
        if params.size > maxActionParams then .atom "unchecked"
        else
          let parts := params ++ #[.atom "token", value.describe true]
          Sexp.form s!"action{params.size}" #[Sexp.form "arrow" parts]
      | none =>
        let parts := params.push (rest.describe true)
        Sexp.form "unchecked-pure" #[Sexp.form "arrow" parts]
    else
      -- The parameters of a function and its result are in one list, also
      -- where the result is itself a function.
      let param := a.describe true
      match b.describe false with
      | .list items =>
        match items[0]? with
        | some (Sexp.atom "arrow") =>
          Sexp.list (#[Sexp.atom "arrow", param] ++ items.extract 1 items.size)
        | _ => Sexp.form "arrow" #[param, .list items]
      | cod => Sexp.form "arrow" #[param, cod]
  | .tuple tys => apply "tuple" tys
  | .erased => .atom "erased"
  | .void | .pureVoid => .atom "token"
  | .proof | .obj => .atom (if supplied then "unchecked" else "object")

partial def Ty.hasObj : Ty → Bool
  | .obj => true
  | .con _ as | .declared _ _ as | .tuple as => as.any hasObj
  | .arrow a b | .result a b => a.hasObj || b.hasObj
  | .var _ | .unboxedFloat | .erased | .proof | .void | .pureVoid => false

def Ty.isErased : Ty → Bool
  | .erased | .proof | .void | .pureVoid => true
  | _ => false

partial def Ty.hasVar (v : Nat) : Ty → Bool
  | .var w => v == w
  | .con _ as | .declared _ _ as | .tuple as => as.any (hasVar v)
  | .arrow a b | .result a b => a.hasVar v || b.hasVar v
  | .unboxedFloat | .erased | .proof | .void | .pureVoid | .obj => false

partial def Ty.hasVars : Ty → Bool
  | .var _ => true
  | .con _ as | .declared _ _ as | .tuple as => as.any hasVars
  | .arrow a b | .result a b => a.hasVars || b.hasVars
  | .unboxedFloat | .erased | .proof | .void | .pureVoid | .obj => false

/-- Whether a type contains a function type. OxCaml code supplies a
function only through a conversion (see `Ty.describe`). -/
partial def Ty.hasFunction : Ty → Bool
  | .arrow .. => true
  | .con _ as | .declared _ _ as | .tuple as => as.any hasFunction
  | .result a b => a.hasFunction || b.hasFunction
  | .var _ | .unboxedFloat | .erased | .proof | .void | .pureVoid | .obj =>
    false

/-- `vars`, with the type variables that occur in a type. -/
partial def Ty.addVars (vars : Std.HashSet Nat) : Ty → Std.HashSet Nat
  | .var v => vars.insert v
  | .con _ as | .declared _ _ as | .tuple as => as.foldl addVars vars
  | .arrow a b | .result a b => b.addVars (a.addVars vars)
  | .unboxedFloat | .erased | .proof | .void | .pureVoid | .obj => vars

/-- One step of `Ty.settle`. The state is the set of lost type variables.
The step adds the type variables of each application that it replaces. -/
partial def Ty.without : Ty → StateM (Std.HashSet Nat) Ty
  | .var v => return if (← get).contains v then .obj else .var v
  | .con n as => return .con n (← as.mapM without)
  | .declared m n as => do
    let as ← as.mapM without
    unless as.any fun a => a.hasObj || a.hasFunction do return .declared m n as
    modify fun lost => as.foldl addVars lost
    return .obj
  | .arrow a b => return .arrow (← a.without) (← b.without)
  | .result a b => return .result (← a.without) (← b.without)
  | .tuple ts => return .tuple (← ts.mapM without)
  | ty => return ty

/-- A type with `Lean_value.t` in place of the lost type variables, and in
place of each application of a declared type to an argument that contains
`Lean_value.t` or a function type.

`Ty.describe` decides from the position of a `Lean_value.t` whether Lean code
or OxCaml code supplies its values. Inside the argument of a declared type
the position does not determine this. OxCaml code both reads and writes an
`IO.Ref (Fin 3)`, for example, through Lean functions that are polymorphic
in the type of its contents. Described as a reference to a `Lean_value.t`,
it would accept a `Fin 9` from OxCaml code. Described as a reference to a
`Lean_value.unchecked`, it would return to OxCaml code a value that every
Lean function accepts. The application is therefore `Lean_value.t` as a
whole. OxCaml code can then only pass it back, through the explicit
conversion. The same holds for an `IO.Ref (Nat → Nat)`, to which OxCaml
code could write a function that is not pure, and for an `IO.Ref (IO Unit)`,
to which it could write an action that has not been through a conversion.

The type variables that occur in a replaced application are lost in turn
(see `lose`), so the replacement is repeated until no further variable is
lost. -/
partial def Ty.settle (lost : Std.HashSet Nat) (ty : Ty) : Ty :=
  let (settled, lost') := ty.without.run lost
  if lost'.size == lost.size then settled else ty.settle lost'

/-- `Ty.settle` for the types of the fields of a type, with the type
variables that are lost in the end. -/
partial def Ty.settleAll (lost : Std.HashSet Nat) (tys : Array Ty) :
    Array Ty × Std.HashSet Nat :=
  let (settled, lost') := (tys.mapM Ty.without).run lost
  if lost'.size == lost.size then (settled, lost) else settleAll lost' tys

/-- The only relevant field of a structure that OxCaml code may build from
that field (see `keepsParams`). The type of the field has no token of a
state of `ST` that mentions a type parameter: such a token is a
`Lean_value.t` (see `toTy`). The type of the field for given arguments is
therefore its type with the translations of the arguments in place of the
parameters, also where an argument is the state of `IO`. An argument that
is the result of an action is a `Lean_value.t` (see `constTy`). A field
`f : ST.Internal.Void IO.RealWorld → α`, which is an action for such an
argument, is then described as a pure function that returns a
`Lean_value.t`. -/
structure TrivialField where
  /-- The type of the field, in terms of the type variables of the
  parameters of the structure. -/
  ty : Ty
  /-- The modules of the units that `ty` names. -/
  modules : Std.HashSet Nat

/-- A type with the given types in place of its type variables, in the
order of their indices. `kept` has the field of each structure that OxCaml
code may build from its only relevant field (see `MliState.kept`).

An application of such a structure in the type was named because the type
of its field had neither `Lean_value.t` nor a function type for its
arguments (see `constTy`). Where its arguments have one of these after
the substitution, the same choice is made again, from the inside outwards:
the application is replaced by the type of the field for the new arguments
if that type has one of them. The types that are substituted have been
through this already, and are not examined again. The state is the set of
the modules of the units that the result names. -/
partial def Ty.subst (kept : Std.HashMap Name (Option TrivialField))
    (tys : Array Ty) : Ty → StateM (Std.HashSet Nat) Ty
  | .var v => return tys[v]?.getD (.var v)
  | .con tag as => return .con tag (← as.mapM (subst kept tys))
  | .declared m n as => do
    let as ← as.mapM (subst kept tys)
    let some (some field) := kept[n]? | return .declared m n as
    unless as.any fun a => a.hasObj || a.hasFunction do return .declared m n as
    let named ← get
    modify fun modules => field.modules.fold (·.insert ·) modules
    let body ← field.ty.subst kept as.toArray
    if body.hasObj || body.hasFunction then return body
    set named
    return .declared m n as
  | .arrow a b => return .arrow (← a.subst kept tys) (← b.subst kept tys)
  | .result a b => return .result (← a.subst kept tys) (← b.subst kept tys)
  | .tuple ts => return .tuple (← ts.mapM (subst kept tys))
  | ty => return ty

structure MliState where
  /-- The types of the module that the interface declares. -/
  types : NameSet := {}
  /-- The descriptions of the variants, records and abstract types, which
  form one recursive group (see `describeType`). -/
  datas : Array Sexp := #[]
  /-- The types that the interfaces of the other loaded units can declare. -/
  foreign : NameSet := {}
  /-- The modules whose types are in `foreign`. -/
  loaded : Std.HashSet Nat := {}
  /-- The modules of the units whose types the interface names. -/
  foreignModules : Std.HashSet Nat := {}
  /-- For each structure with one relevant field encountered so far, that
  field if OxCaml code may build the structure from it (see
  `keepsParams`). -/
  kept : Std.HashMap Name (Option TrivialField) := {}
  /-- The type variables in scope that the translation in progress has lost
  (see `lose`). -/
  lost : Std.HashSet Nat := {}
  /-- The Lean names of the binders of the declaration being translated
  that have type variables, in order (see `toTy`). -/
  binders : Array Name := #[]
  /-- Whether a parameter on the spine of the type of the declaration being
  translated is a proof (see `toTy`). -/
  takesProof : Bool := false

structure MliContext where
  modIdx : ModuleIdx
  /-- The type variables in scope (see `Ty.var`). -/
  vars : List (FVarId × Nat) := []
  /-- Whether binders of types should become type variables. This is only the
  case on the spine of the type of a declaration, as OxCaml types are
  prenex. -/
  bind : Bool := false
  /-- The number of trivial structures whose fields are being examined (see
  `maxTrivialDepth`). -/
  depth : Nat := 0

abbrev TyM := ReaderT MliContext (StateRefT MliState MetaM)

/-- The number of trivial structures, each the type of the relevant field of
the previous one, beyond which the translation of a type no longer examines
their fields. The type is then `Lean_value.t`. This bounds the translation
of a type whose examination does not end. -/
def maxTrivialDepth : Nat := 32

/-- As in `toLCNFType`. -/
partial def whnfEta (type : Expr) : MetaM Expr := do
  let type ← Meta.withTransparency .all (Meta.whnf type)
  let type' := type.eta
  if type' != type then whnfEta type' else return type

/-- Whether a binder of the given type binds a type. The statement of a
hypothesis is not reduced to determine this. Its reduction can evaluate any
computation that the statement names, and Lean does not reduce it either
(see `toLCNFType`). -/
def isTypeBinder (type : Expr) : MetaM Bool := do
  if ← Meta.isProp type then return false
  match ← whnfEta type with
  | .sort .zero => return false
  | .sort _ => return true
  | _ => return false

/- CR mshinwell: A Lean type has an OxCaml type that a client can build only
where every value that the client can build is a value of the Lean type.
Anything else is abstract, private or `Lean_value.t`, and a declaration that
takes a proof is not exported. A client names a conversion to pass a value
that has no OxCaml type, or a function. What the typed interface may
export is the decision D1 of lean/doc/LEAN-KNOWN-ISSUES.md, which has the counts
of the types and values of `Init`, `Std` and `Lean` that this changes. -/

/-- Whether every parameter of an inductive type is a type. An OxCaml type
has a parameter for each of these, and for no other parameter. A parameter
that is a value (an instance or a proposition, for example) or a family of
types would have none. Two Lean types that differ in such a parameter would
then be the same OxCaml type, and a client could pass a value of one to
Lean code that expects a value of the other. With

    structure Choice (b : Bool) (α β : Type) where
      item : if b then α else β
      tag : String

that code would read an `α` as a `β`. With `Fin n`, it would take a number
to be below a bound that it exceeds. An inductive type that has such a
parameter therefore has no OxCaml type, whether or not the parameter occurs
in its constructors. Its values have the type `Lean_value.t`, as those of
an indexed family have. -/
def hasOnlyTypeParams (info : InductiveVal) : MetaM Bool :=
  Meta.forallBoundedTelescope info.type (some info.numParams) fun ps _ =>
    ps.allM fun p => do isTypeBinder (← Meta.inferType p)

/-- The trivial structure information of a type, if it can be determined.
`toImpure` treats more structures as trivial than `toMono` does. -/
def trivialStructure? (n : Name) :
    CoreM (Option (Option TrivialStructureInfo)) := do
  try
    match ← hasTrivialImpureStructure? n with
    | some info => return some (some info)
    | none => return some (← hasTrivialStructure? n)
  catch _ => return none

/-- Whether an inductive type has `computed_field`s, whose values Lean stores
in the blocks of the type. Lean builds these blocks with the constructors of
another type, which have the values as extra fields, and matches on them
through an overridden `casesOn` (as in `toMono`). The constructors of the type
itself do not describe its blocks, so OxCaml code must neither match on them
nor build them. -/
def hasComputedFields (env : Environment) (n : Name) : Bool :=
  (getImplementedBy? env (mkCasesOnName n)).isSome

/-- The largest number of pointer fields that an OxCaml block can have before
its scalar fields. The header of such a block records one more than that
number, in eight bits. -/
def maxMixedObjects : Nat := 254

/-- Whether the objects of a constructor have scalar fields after more
pointer fields than an OxCaml block can have before its scalar fields. The
pointer fields include the pointer to the object that contains the fields
that do not fit, if there is one. -/
def isTooWide (ctor : CtorInfo) : Bool :=
  ctor.size > maxMixedObjects && (ctor.usize > 0 || ctor.ssize > 0)

/-- Whether OxCaml code may build the values of an inductive type, as far as
the declaration of the type shows. This is not the case for a type that has
a field that is erased at run time: a proof, a type, a proposition or a
family of these. Lean code relies on a proof, and a field that is a type
determines what another field contains, but OxCaml code would supply
neither. It is not the case either for a type that is private or has a
private constructor, whose values Lean code outside its module cannot build
either. -/
def isConstructible (info : InductiveVal) : CoreM Bool := do
  if isPrivateName info.name || info.ctors.any isPrivateName then return false
  try
    for c in info.ctors do
      let layout ← getCtorLayout c
      if layout.fieldInfo.any (· matches .erased | .void) then return false
    return true
  catch _ => return false

/-- Whether all constructors of a type have a layout that can be described. -/
def hasSimpleLayout (info : InductiveVal) : CoreM Bool := do
  try
    for c in info.ctors do
      let layout ← getCtorLayout c
      if layout.fieldInfo.any (· matches .spilled ..) then return false
      if isTooWide layout.ctorInfo then return false
    return true
  catch _ => return false

/-- The parameters of an inductive type, which are all types (see
`hasOnlyTypeParams`), with their type variables. -/
def typeParamVars (ps : Array Expr) : List (FVarId × Nat) :=
  ps.toList.zipIdx.map fun (p, index) => (p.fvarId!, index)

/-- `act`, which translates the type of the declaration `n` of the module
`modIdx`, or examines or declares the type `n`. An error that `act` raises
then names the module and the declaration. This includes the errors that
Lean raises when a reduction exceeds one of its limits, which carry no
position. -/
def translating [Monad m] [MonadEnv m] [MonadRuntimeException m]
    [MonadError m] (modIdx : ModuleIdx) (n : Name) (act : m α) : m α :=
  tryCatchRuntimeEx act fun e => do
    let place := match (← getEnv).header.moduleNames[modIdx]? with
      | some modName => m!"module {modName}, "
      | none => m!""
    throwError "{place}declaration {n}: {e.toMessageData}"

/-- The inductive types that have a type of OxCaml or of the runtime (see the
table of `constTy`). The interface of their module does not declare them: a
declaration would be a second OxCaml type for their values, which no value
of an interface has. -/
def tableTypes : List Name :=
  [``Nat, ``Int, ``Char, ``ByteArray, ``FloatArray, ``String, ``UInt8,
   ``UInt16, ``UInt32, ``Int8, ``Int16, ``Int32, ``UInt64, ``USize, ``Float,
   ``Float32, ``Bool, ``Decidable, ``PUnit, ``Array, ``Thunk, ``Task, ``List,
   ``Option, ``Prod, ``EST.Out, ``ST.Out]

/-- The inductive types of a module that its interface can declare, sorted by
name. A structure with one relevant field comes with the description of that
field. Its interface declares it either with that field, as a type that has
the representation of the field, or as an abstract type (see
`trivialFields`). The other types are those whose interface declares them
as variants, records or abstract types.
A type that has a parameter that is not a type is not among them (see
`hasOnlyTypeParams`), nor is a type of `tableTypes`. -/
def declaredTypes (modIdx : ModuleIdx) :
    CoreM (Array (Name × InductiveVal × Option TrivialStructureInfo)) := do
  let env ← getEnv
  let mut out := #[]
  for n in moduleConstants env modIdx do
    let some (.inductInfo info) := env.find? n | continue
    if env.getModuleIdxFor? n != some modIdx then continue
    if isRuntimeBuiltinType n || info.numIndices != 0 || info.isUnsafe then
      continue
    if tableTypes.contains n then continue
    unless ← translating modIdx n (hasOnlyTypeParams info).run' do
      continue
    let some trivial ← trivialStructure? n | continue
    if trivial.isSome || hasComputedFields env n || (← hasSimpleLayout info)
    then out := out.push (n, info, trivial)
  return out.qsort fun a b => Name.lt a.1 b.1

/-- Records the types that the interface of another unit can declare. -/
def loadForeignTypes (modIdx : ModuleIdx) : TyM Unit := do
  if (← get).loaded.contains modIdx.toNat then return
  let types ← declaredTypes modIdx
  modify fun s =>
    { s with
      loaded := s.loaded.insert modIdx.toNat
      foreign := types.foldl (fun set (n, _) => set.insert n) s.foreign }

/-- Records that the interface declares a type of the module. -/
def registerType (n : Name) : TyM Unit :=
  modify fun s => { s with types := s.types.insert n }

/-- The description of the declaration of a type of the module: its Lean
name, the Lean names of its parameters, and what it is declared as (see the
head of this file). -/
def describeType (info : InductiveVal) (kind : Sexp) : MetaM Sexp :=
  Meta.forallBoundedTelescope info.type (some info.numParams) fun ps _ => do
    let params ← ps.mapM (·.fvarId!.getUserName)
    return Sexp.form "type" #[.name info.name, .list (params.map .name), kind]

/-- The OxCaml type of an unboxed constructor field. Such fields are stored
unboxed, after the others. The types are `int64_u`, `nativeint_u`, `float#`,
`float32_u` and `int#`. -/
def scalarTy (type : Expr) : Ty :=
  match type with
  | .const ``UInt64 _ => .con "unboxed-uint64" []
  | .const ``USize _ => .con "unboxed-usize" []
  | .const ``Float _ => .unboxedFloat
  | .const ``Float32 _ => .con "unboxed-float32" []
  | _ => .con "unboxed-small" []

/-- Whether the numbers that OxCaml code can store in an unboxed field of
the type `storage` (see `scalarTy`) are the values of the Lean type of the
field, of which `ty` is the translation. This is the case where the Lean
type is that of the stored number: `UInt64`, `USize`, `Float` or `Float32`.
It is not the case for `int#`, which has more numbers than a `Bool`, a
`Char`, an enumeration or an integer of at most 32 bits. Where Lean
represents a structure by a number, the translation of the structure is not
a number (see `storesAll`). -/
def Ty.isUnboxed (storage ty : Ty) : Bool :=
  match storage, ty with
  | .con "unboxed-uint64" [], .con "uint64" [] => true
  | .con "unboxed-usize" [], .con "usize" [] => true
  | .unboxedFloat, .con "float" [] => true
  | .con "unboxed-float32" [], .con "float32" [] => true
  | _, _ => false

/-- Records that the translation dropped `e`, which is part of a Lean type,
or turned it into `Lean_value.t`. The type variables in scope that occur in
`e` are then lost: OxCaml no longer relates these occurrences to the others.
Parts that are erased at run time, such as proofs, are not recorded. -/
def lose (e : Expr) : TyM Unit := do
  for (x, v) in (← read).vars do
    if e.containsFVar x then
      modify fun s => { s with lost := s.lost.insert v }

/-- The result of `act`, with the type variables that it lost. -/
def withLost (act : TyM α) : TyM (α × Std.HashSet Nat) := do
  let outer := (← get).lost
  modify fun s => { s with lost := {} }
  let result ← act
  let lost := (← get).lost
  modify fun s => { s with lost := outer }
  return (result, lost)

/-- Whether a type is the state of `IO`. -/
def isStateOfIO (type : Expr) : MetaM Bool := do
  return (← whnfEta type) matches
    .proj ``Subtype 0 (.const ``IO.RealWorld.nonemptyType _)

/-- Whether a type is that of the result of an action of `ST` or `EST` for
the state of `IO`: the result of an action of `IO`, `BaseIO` or `EIO`. -/
def isOutOfIO (type : Expr) : MetaM Bool := do
  match ← whnfEta type with
  | .app (.app (.const ``ST.Out _) σ) _ => isStateOfIO σ
  | .app (.app (.app (.const ``EST.Out _) _) σ) _ => isStateOfIO σ
  | _ => return false

/-- The state of a token of `ST` or `EST`, if `type` is the type of such a
token. A proposition is not the type of a token, and is not reduced: `toTy`
does not reduce the statement of a proof either, which can need a long
computation. -/
def stateOfToken? (type : Expr) : MetaM (Option Expr) := do
  if ← Meta.isProp type then return none
  match ← whnfEta type with
  | .proj ``Subtype 0 (.app (.const ``ST.Internal.Void.nonemptyType _) σ) =>
    return some σ
  | _ => return none

mutual

/-- The OxCaml type of the values of a Lean type. `token` is the state of
the token that a function takes, where `type` is the type of the result of
that function (see `constTy`). -/
partial def toTy (type : Expr) (token : Option Expr := none) : TyM Ty := do
  if ← Meta.isProp type then return .proof
  let type ← whnfEta type
  match type with
  | .sort _ => return .erased
  | .forallE n d b bi =>
    let dom ← withReader (fun c => { c with bind := false }) (toTy d)
    let ctx ← read
    let bindVar ← pure ctx.bind <&&> isTypeBinder d
    Meta.withLocalDecl n bi d fun x => do
      -- Only the binders on the spine of the type of a declaration have
      -- type variables. Each is in the scope of those before it, so its
      -- index is the number of variables in scope.
      if bindVar then modify fun s => { s with binders := s.binders.push n }
      let vars :=
        if bindVar then (x.fvarId!, ctx.vars.length) :: ctx.vars else ctx.vars
      -- The result of an action has the type of its value only here, as
      -- the result of a function that takes the token of its state (see
      -- `constTy`).
      let token ← stateOfToken? d
      -- As in `toMonoType`, functions returning something erased are erased.
      match ← withReader (fun c => { c with vars })
          (toTy (b.instantiate1 x) token) with
      | .erased => return .erased
      | .proof => return .proof
      | cod =>
        -- A function that takes a proof relies on it, and OxCaml code has
        -- none to pass. Such a function has no OxCaml type. The domain is a
        -- proposition, or a structure that contains nothing else at these
        -- arguments, such as `PLift p`.
        if dom matches .proof then
          if ctx.bind then modify fun s => { s with takesProof := true }
          else
            lose type
            return .obj
        -- A function that takes the token of the state of `IO` is an
        -- action only where it returns the result of an action for that
        -- state. Lean code treats any other function of the token as a
        -- pure function: it can call it twice with one token, and use a
        -- proof about one result for the other. The function is then the
        -- type of a pure function (see `Ty.action?`). Its token keeps the
        -- type of the token: as a `Lean_value.erased`, a token that is `()`
        -- could reach Lean code that applies a family of types (see
        -- `Ty.describe`).
        if dom matches .void then
          unless ← isOutOfIO (b.instantiate1 x) do
            return .arrow .pureVoid cod
        return .arrow dom cod
  -- The token of the state of `ST` and `EST`. A function that takes it is
  -- an action only where the state is that of `IO`. Pure Lean code can run
  -- an action of `ST σ` for any other state `σ`, with a token that
  -- `ST.Internal.Void.mk` creates from a value of `σ`, as `runST` does. A
  -- function that takes such a token is therefore a pure function (see
  -- `Ty.action?`). Pure Lean code also relies on nothing else running the
  -- action, so OxCaml code must not have a token of such a state. The type
  -- of the token of `IO` for it would let OxCaml code run, from an action
  -- of `IO`, an action that Lean code supplies for the state `Unit`, or
  -- for a type variable. The token is therefore a `Lean_value.t`.
  -- It is erased at run time, so its state is not lost (see `lose`).
  | .proj ``Subtype 0 (.app (.const ``ST.Internal.Void.nonemptyType _) σ) =>
    return if ← isStateOfIO σ then .void else .obj
  -- `IO.RealWorld`, which only occurs as the type of the state of `IO`. No
  -- value has this type at run time. It is a type of its own, so that a
  -- type that has the state of `ST` as a parameter is a different OxCaml
  -- type at the state of `IO` and at any other state. OxCaml code could
  -- otherwise pass a structure that contains an action of `IO` where pure
  -- Lean code runs an action of `ST` for the state `Unit`.
  | .proj ``Subtype 0 (.const ``IO.RealWorld.nonemptyType _) =>
    return .con "real-world" []
  | _ =>
    match type.getAppFn with
    | .const c us =>
      -- A type argument that is a sort or a family of types stands for
      -- values that are erased at run time. `Lean_value.erased` in its place
      -- would be the argument for every sort and every family. Two Lean
      -- types that differ in such an argument would then be one OxCaml type.
      -- The application therefore has no OxCaml type. An argument that is
      -- the type of the token is treated in the same way.
      let ty ← constTy c us type.getAppArgs token
      let args := match ty with
        | .con _ args | .declared _ _ args | .tuple args => args
        | .result ok error => [ok, error]
        | _ => []
      if args.any (·.isErased) then
        lose type
        return .obj
      return ty
    | .fvar x =>
      -- A type variable is not applied, since it stands for a type.
      match (← read).vars.lookup x, type.isApp with
      | some v, false => return .var v
      | _, _ =>
        lose type
        return .obj
    | _ =>
      lose type
      return .obj

partial def constTy (c : Name) (us : List Level) (args : Array Expr)
    (token : Option Expr := none) : TyM Ty := do
  -- An argument that is a proposition stands for proofs, which OxCaml code
  -- cannot supply.
  let arg (i : Nat) : TyM Ty := do
    match ← withReader (fun c => { c with bind := false }) (toTy args[i]!) with
    | .proof => return .obj
    | ty => return ty
  let lost : TyM Ty := do
    args.forM lose
    return .obj
  -- Whether `σ` is the state of the token that the function takes of which
  -- the type is the result. The two states are one expression, or both
  -- reduce to the state of `IO`, as `isOutOfIO` requires of an action. The
  -- state of the token is tested first, since `toTy` has reduced it already
  -- to translate the token. The state of the result is then reduced only
  -- for the token of `IO`, where `isOutOfIO` reduces it as well. Its
  -- reduction can need a long computation.
  let ofToken (σ : Expr) : TyM Bool := do
    let some τ := token | return false
    if σ == τ then return true
    isStateOfIO τ <&&> isStateOfIO σ
  -- The types of this table are listed in `tableTypes`.
  match c, args.size with
  | ``Nat, 0 => return .con "nat" []
  | ``Int, 0 => return .con "int" []
  | ``Char, 0 => return .con "char" []
  | ``ByteArray, 0 => return .con "byte-array" []
  | ``FloatArray, 0 => return .con "float-array" []
  | ``String, 0 => return .con "string" []
  -- An integer of at most 32 bits is an immediate. Its type is abstract,
  -- since an OxCaml `int` has more values. A signed integer is a structure
  -- that contains the unsigned integer with the same bits, which is not the
  -- number that OxCaml code would write.
  | ``UInt8, 0 => return .con "uint8" []
  | ``UInt16, 0 => return .con "uint16" []
  | ``UInt32, 0 => return .con "uint32" []
  | ``Int8, 0 => return .con "int8" []
  | ``Int16, 0 => return .con "int16" []
  | ``Int32, 0 => return .con "int32" []
  | ``UInt64, 0 => return .con "uint64" []
  | ``USize, 0 => return .con "usize" []
  | ``Float, 0 => return .con "float" []
  | ``Float32, 0 => return .con "float32" []
  | ``Bool, 0 => return .con "bool" []
  -- A decision of a proposition is represented as a `Bool`. Lean code that
  -- receives `true` relies on the proposition, so only Lean code may create
  -- a decision. The proposition is erased at run time, and is not lost.
  | ``Decidable, 1 => return .obj
  | ``PUnit, 0 => return .con "unit" []
  | ``Array, 1 => return .con "array" [← arg 0]
  | ``Thunk, 1 => return .con "thunk" [← arg 0]
  | ``Task, 1 => return .con "task" [← arg 0]
  | ``List, 1 => return .con "list" [← arg 0]
  | ``Option, 1 => return .con "option" [← arg 0]
  | ``Prod, 2 => return .tuple [← arg 0, ← arg 1]
  -- The results of `EST` (and hence `IO`) actions, and of `ST` (and hence
  -- `BaseIO`) actions. The type of the state is that of a token that is
  -- never stored, so Lean represents `ST.Out σ α` as it represents `α`.
  -- The result has the OxCaml type of its value only as the result of a
  -- function that takes the token of the same state, which is how an
  -- action returns it. Anywhere else it is a `Lean_value.t`: as the
  -- argument of a type, in a field, as a parameter, and as the result of
  -- any other function. `W (ST.Out σ α)` and `W α` would otherwise be one
  -- OxCaml type. With the field `f : ST.Internal.Void IO.RealWorld → β` in
  -- `W β`, that field is an action of `BaseIO` in the first and a pure
  -- function of the token in the second (see `toTy`). OxCaml code could
  -- then pass a structure that holds a counter where Lean code calls the
  -- field twice with one token. The same holds for `EST.Out ε σ α`, which
  -- would be one OxCaml type for the state of `IO` and for any other
  -- state.
  | ``EST.Out, 3 =>
    unless ← ofToken args[1]! do return ← lost
    return .result (← arg 2) (← arg 0)
  | ``ST.Out, 2 =>
    unless ← ofToken args[0]! do return ← lost
    -- A value that is a type or a family is erased at run time, but an
    -- action that returns one is not: `BaseIO Prop` can have effects. With
    -- the result `Ty.erased`, `toTy` would take the action for a family
    -- and erase it. OxCaml code would then receive the action as a
    -- `Lean_value.erased`, and could pass it where Lean code applies a
    -- family, which would run the action. The result is therefore a
    -- `Lean_value.t`. It is erased at run time, so its type variables are
    -- not lost (see `lose`).
    match ← arg 1 with
    | .erased => return .obj
    | value => return value
  | _, _ =>
  if isRuntimeBuiltinType c then return ← lost
  let some (.inductInfo info) := (← getEnv).find? c | return ← lost
  if info.numIndices != 0 || args.size != info.numParams || info.isUnsafe then
    return ← lost
  let typed ← hasOnlyTypeParams info
  let ctx ← read
  let inModule := (← getEnv).getModuleIdxFor? c == some ctx.modIdx
  let some (idx, modName) ← moduleOf? c | return ← lost
  -- Whether the interface of the unit of the type declares it.
  let declared : TyM Bool := do
    if inModule then return (← get).types.contains c
    loadForeignTypes idx
    return (← get).foreign.contains c
  match ← trivialStructure? c with
  | none => lost
  | some trivial =>
    let mut props := false
    if let some trivial := trivial then
      if ctx.depth > maxTrivialDepth then return ← lost
      -- A structure whose field is a proof for these arguments, such as
      -- `PLift p`, is erased at run time as a proof is.
      props ← args.anyM (Meta.isProp ·)
      if props then
        if (← trivialTy trivial us args) matches .proof then return .proof
    -- A type that has a parameter that is not a type has no OxCaml type,
    -- also where Lean represents it by its only field: for these arguments
    -- it would be the OxCaml type of that field.
    if !typed then return ← lost
    unless ← declared do return ← lost
    let tys ← (List.range args.size).mapM arg
    if let some trivial := trivial then
      -- A structure with one relevant field that OxCaml code may build is
      -- the type of that field where, for these arguments, that type
      -- contains `Lean_value.t` or a function type. These are
      -- described according to their positions (see `Ty.describe`), so OxCaml
      -- code names a conversion to supply them. No declared type has such
      -- a type as an argument (see `Ty.settle`), so it does not matter
      -- that two structures are then one OxCaml type.
      -- The type of the field for these arguments is its type in terms of
      -- the type parameters, with the translations of the arguments in
      -- their place. The arguments are then translated once, however deep
      -- the structures are nested. This is not the translation of the
      -- field where an argument is a proposition, a sort or a family, so
      -- the structure is named there, and `Ty.settle` or `toTy` replaces
      -- the application.
      -- A structure that the type of the field names is treated in the
      -- same way for its arguments after the substitution (see `Ty.subst`).
      if !props && !tys.any (·.isErased) then
        if let some field ← keepsParams c info trivial then
          let kept := (← get).kept
          let (body, modules) :=
            (field.ty.subst kept tys.toArray).run field.modules
          if body.hasObj || body.hasFunction then
            modify fun s =>
              { s with
                foreignModules := modules.fold (·.insert ·) s.foreignModules }
            return body
    -- A structure with one relevant field is otherwise named as the other
    -- types are. Lean represents its values by those of the field, but it
    -- is not the type of the field (see `trivialFields`).
    if !inModule then
      modify fun s =>
        { s with foreignModules := s.foreignModules.insert idx.toNat }
    return .declared modName c tys

/-- The type of the only relevant field of a trivial structure. -/
partial def trivialTy (trivial : TrivialStructureInfo) (us : List Level)
    (args : Array Expr) : TyM Ty := do
  let lost : TyM Ty := do
    args.forM lose
    return .obj
  let some (.ctorInfo ctor) := (← getEnv).find? trivial.ctorName | lost
  if us.length != ctor.levelParams.length then return ← lost
  let type := ctor.type.instantiateLevelParams ctor.levelParams us
  let type ← Meta.instantiateForall type args[*...trivial.numParams]
  Meta.forallBoundedTelescope type (some ctor.numFields) fun fields _ => do
    let some field := fields[trivial.fieldIdx]? | lost
    withReader (fun c => { c with bind := false, depth := c.depth + 1 })
      (toTy (← Meta.inferType field))

/-- The type of the only relevant field of a trivial structure, in terms of
the type variables of its parameters, with the type variables that it
loses. The type is settled, as the type of any field is (see
`dataFields`). -/
partial def trivialBody (info : InductiveVal) (trivial : TrivialStructureInfo) :
    TyM (Ty × Std.HashSet Nat) :=
  Meta.forallBoundedTelescope info.type (some info.numParams) fun ps _ => do
    let vars := typeParamVars ps
    let ctx := { modIdx := (← read).modIdx, vars }
    let (ty, lost) ← withLost <| withReader (fun _ => ctx)
      (trivialTy trivial (info.levelParams.map mkLevelParam) ps)
    let (tys, lost) := Ty.settleAll lost #[ty]
    return (tys[0]!, lost)

/-- The only relevant field of a trivial structure, if OxCaml code may
build the structure from that field. This requires that OxCaml code may
build its values (see `isConstructible`), and that the translation of the
type of the field does not contain `Lean_value.t`. It also requires that
this type determines the type parameters of the structure: its translation
mentions every type parameter and loses none. A client could otherwise give
a value of the structure another type parameter than the one it has. A
structure that fails one of these conditions is declared abstract, with all
its type parameters (see `trivialFields`). A structure that depends on
itself is treated in the same way. -/
partial def keepsParams (c : Name) (info : InductiveVal)
    (trivial : TrivialStructureInfo) : TyM (Option TrivialField) := do
  if let some kept := (← get).kept[c]? then return kept
  modify fun s => { s with kept := s.kept.insert c none }
  -- The interface only names the units of the type of the field where it
  -- has that type (see `constTy` and `trivialFields`).
  let named := (← get).foreignModules
  modify fun s => { s with foreignModules := {} }
  let (ty, lost) ← trivialBody info trivial
  let modules := (← get).foreignModules
  let kept := (← isConstructible info) && !ty.isErased && !ty.hasObj
    && (List.range info.numParams).all fun v =>
      ty.hasVar v && !lost.contains v
  let field := if kept then some { ty, modules } else none
  modify fun s =>
    { s with kept := s.kept.insert c field, foreignModules := named }
  return field

/-- Whether OxCaml code may store any number of the type `storage` in an
unboxed field of the Lean type `type`, of which `ty` is the translation.
This is the case where the Lean type is that of the stored number (see
`Ty.isUnboxed`). It is also the case where the Lean type is a structure
with one relevant field that the interface declares with that field, and
not as a private type (see `trivialFields`), if the same holds for the type
of that field. OxCaml code can build any value of such a structure from a
value of its field, so every number that it can store in the unboxed field
is a value that it can build in any case. `Int64`, which is a structure of
a `UInt64`, is an example. A structure that has a proof about the number,
or a private constructor, is not declared with its field. -/
partial def storesAll (storage ty : Ty) (type : Expr) : TyM Bool := do
  if storage.isUnboxed ty then return true
  let type ← whnfEta type
  let .const c us := type.getAppFn | return false
  let args := type.getAppArgs
  let env ← getEnv
  let some (.inductInfo info) := env.find? c | return false
  if info.numIndices != 0 || args.size != info.numParams || info.isUnsafe then
    return false
  let some (some trivial) ← trivialStructure? c | return false
  unless ← hasOnlyTypeParams info do return false
  let some field ← keepsParams c info trivial | return false
  if field.ty.hasFunction then return false
  let some (.ctorInfo ctor) := env.find? trivial.ctorName | return false
  if us.length != ctor.levelParams.length then return false
  let ctorType := ctor.type.instantiateLevelParams ctor.levelParams us
  let ctorType ← Meta.instantiateForall ctorType args[*...trivial.numParams]
  Meta.forallBoundedTelescope ctorType (some ctor.numFields) fun fields _ => do
    let some x := fields[trivial.fieldIdx]? | return false
    let type ← Meta.inferType x
    let ty ← withReader (fun c => { c with bind := false }) (toTy type)
    storesAll storage ty type

/-- The fields of the blocks of a constructor, in order: the pointers, then the
word-sized scalars, then the other scalars in order of offset (see
`make_block` in lcnf_to_flambda.ml). A field that Lean stores unboxed has
the type of its storage, whatever its Lean type. The second component of
the result is whether OxCaml code may store any number of that type in
every such field (see `storesAll`). The type of the storage replaces the
Lean type of the field, so the type variables that occur in the latter are
lost. -/
partial def ctorFields (ctor : ConstructorVal) : TyM (Array Ty × Bool) := do
  let layout ← getCtorLayout ctor.name
  let arity := ctor.numParams + ctor.numFields
  Meta.forallBoundedTelescope ctor.type (some arity) fun xs _ => do
    let vars := typeParamVars xs[*...ctor.numParams]
    let mut objects := #[]
    let mut usizes := #[]
    let mut scalars := #[]
    let mut writable := true
    for i in [0:ctor.numFields] do
      let some x := xs[ctor.numParams + i]? | continue
      let type ← Meta.inferType x
      let ty ←
        withReader (fun c => { c with vars, bind := false }) (toTy type)
      let ty := if ty.isErased then .obj else ty
      let unboxed (storage : Ty) : TyM Bool := do
        withReader (fun c => { c with vars }) (lose type)
        withReader (fun c => { c with vars }) (storesAll storage ty type)
      match layout.fieldInfo[i]? with
      | some (.object index _) => objects := objects.push (index, ty)
      | some (.usize index) =>
        let storage := .con "unboxed-usize" []
        usizes := usizes.push (index, storage)
        writable := (← unboxed storage) && writable
      | some (.scalar _ offset type) =>
        let storage := scalarTy type
        scalars := scalars.push (offset, storage)
        writable := (← unboxed storage) && writable
      | _ => pure ()
    let sorted (fields : Array (Nat × Ty)) :=
      fields.qsort (·.1 < ·.1) |>.map (·.2)
    return (sorted objects ++ sorted usizes ++ sorted scalars, writable)

end

/-- The fields of the constructors of a type of the module, and whether
OxCaml code may build its values as well as read them, or `none` if the
type is declared abstract. A type with
computed fields is abstract, since OxCaml code can only pass its values
around. So is a type whose values OxCaml code may not build (see
`isConstructible`), and a type that has a field whose type contains
`Lean_value.t`, since the interface does not describe the values of that
field. So is a type whose fields do not determine its type parameters:
their types do not mention one of the parameters, or lose one (see `lose`).
A client could otherwise build a value of the type, from the fields of
another one, with a type parameter that the value does not have.

OxCaml code may not build the values of a type that has a field whose type
contains a function type, since it could store a function that is not pure,
or one that has not been through a conversion (see `Ty.describe`).

The types of the fields are settled as the type of a value is (see
`Ty.settle`), so that a Lean type is the same OxCaml type in a field and
in a value. A declared type applied to a function type is then
`Lean_value.t` in a field too. OxCaml code could otherwise read the field
and write such a function into its value, through a Lean function that is
polymorphic in the argument of the declared type. The type variables that
this loses count as lost. -/
def dataFields (info : InductiveVal) :
    TyM (Option (Array (ConstructorVal × Array Ty) × Bool)) := do
  let env ← getEnv
  if hasComputedFields env info.name then return none
  unless ← isConstructible info do return none
  let ((ctors, writable), lost) ← withLost do
    let mut ctors := #[]
    let mut writable := true
    for c in info.ctors do
      let some (.ctorInfo ctor) := env.find? c | continue
      let (tys, all) ← ctorFields ctor
      ctors := ctors.push (ctor, tys)
      writable := writable && all && !tys.any (·.hasFunction)
    return (ctors, writable)
  if ctors.any fun (_, tys) => tys.any (·.hasObj) then return none
  let (tys, lost) := Ty.settleAll lost (ctors.flatMap (·.2))
  let mut settled := #[]
  let mut first := 0
  for (ctor, fields) in ctors do
    let last := first + fields.size
    settled := settled.push (ctor, tys.extract first last)
    first := last
  let kept := (List.range info.numParams).all fun v =>
    !lost.contains v && tys.any (·.hasVar v)
  return if kept then some (settled, writable) else none

/-- The constructor and the field of a structure with one relevant field
(see `trivialStructure?`), in the form of the result of `dataFields`, or
`none` if the structure is declared abstract. Lean represents a value of
such a structure by the value of the field. The structure is declared as a
record or a variant with the attribute `[@@unboxed]`, which has the
representation of its field in OxCaml and is a type of its own. An
abbreviation of the type of the field would be one OxCaml type for every
structure that has a field of that type. A client could then pass a value
of an abstract type applied to one of these structures where Lean code
expects it applied to another.

The structure is declared with its field only if OxCaml code may build it
from that field (see `keepsParams`), in which case it has no other field.
Where the type of the field contains a function type, as for a class with
one method, the declaration is private, as for any type that has such a
field (see `dataFields`). The type of a value is then the type of the field
(see `constTy`), whatever the arguments. `Callback α` with the field
`run : Nat → α` is the type of a pure function at `Callback Nat`, and that
of a function that returns an action at `Callback (BaseIO Nat)`. -/
def trivialFields (info : InductiveVal) (trivial : TrivialStructureInfo) :
    TyM (Option (Array (ConstructorVal × Array Ty) × Bool)) := do
  let some field ← keepsParams info.name info trivial | return none
  let some (.ctorInfo ctor) := (← getEnv).find? trivial.ctorName | return none
  modify fun s =>
    { s with
      foreignModules := field.modules.fold (·.insert ·) s.foreignModules }
  return some (#[(ctor, #[field.ty])], !field.ty.hasFunction)

/-- Whether a type with the given constructors is declared as a record. A
structure whose fields are all floats is not, since OxCaml would store a
record of floats differently. -/
def isRecord (env : Environment) (info : InductiveVal)
    (ctors : Array (ConstructorVal × Array Ty)) : Bool :=
  match ctors with
  | #[(_, tys)] =>
    isStructure env info.name && !tys.isEmpty
      && !tys.all (· matches .unboxedFloat)
  | _ => false

/-- The Lean names of the fields of a record type, in the order of the
fields of its blocks (see `ctorFields`). -/
def recordFieldNames (info : InductiveVal) (ctor : ConstructorVal) :
    CoreM (Array Name) := do
  let layout ← getCtorLayout ctor.name
  let fieldNames := getStructureFields (← getEnv) info.name
  let mut fields := #[]
  for h : i in [0:layout.fieldInfo.size] do
    let key ← match layout.fieldInfo[i] with
      | .object index _ => pure index
      | .usize index => pure index
      | .scalar _ offset _ =>
        pure (layout.ctorInfo.size + layout.ctorInfo.usize + offset)
      | _ => continue
    fields := fields.push (key, fieldNames[i]?.getD (.mkSimple s!"field{i}"))
  return (fields.qsort (·.1 < ·.1)).map (·.2)

/-- Declares the types of the module (see `declaredTypes`). -/
def declareTypes (modIdx : ModuleIdx) : TyM Unit := do
  let env ← getEnv
  let declared ← declaredTypes modIdx
  -- The types can refer to each other, so all of them are registered before
  -- any field is translated.
  for (n, _, _) in declared do registerType n
  for (n, info, trivial) in declared do translating modIdx n do
    let fields ← match trivial with
      | some trivial => trivialFields info trivial
      | none => dataFields info
    let kind ←
      match fields with
      | none => pure (Sexp.atom "abstract")
      | some (ctors, writable) =>
        -- OxCaml code could store, in an unboxed field, a number that is
        -- not a value of the Lean type of the field. In a field whose type
        -- contains a function type, it could store a function that is not
        -- pure, or one that has not been through a conversion. A type that
        -- has such a field is therefore private: OxCaml code reads its
        -- values, and only Lean code builds them. Its fields are described
        -- as Lean code supplies them.
        let marks :=
          #[Sexp.atom (if writable then "public" else "private")]
            ++ (if trivial.isSome then #[Sexp.atom "unboxed"] else #[])
        if isRecord env info ctors then
          let names ← recordFieldNames info ctors[0]!.1
          let fields := (names.zip ctors[0]!.2).map fun (name, ty) =>
            Sexp.list #[.name name, ty.describe]
          pure (Sexp.form "record" (marks ++ fields))
        else
          let alts := ctors.map fun (ctor, tys) =>
            Sexp.list (#[.name ctor.name] ++ tys.map (·.describe))
          pure (Sexp.form "variant" (marks ++ alts))
    let decl ← describeType info kind
    modify fun s => { s with datas := s.datas.push decl }

/-- Makes the type of a declaration agree with its parameters in LCNF, which
are the arguments that its closure takes. -/
def fixParams (ty : Ty) (ps : List (Param .impure)) : Option Ty :=
  match ps, ty with
  | [], ty => some ty
  | p :: ps, .arrow dom cod =>
    -- A parameter whose type the translation has found to be a type, a
    -- family or the token of the state of `IO` keeps that type only where
    -- LCNF erases the parameter too, or has it as a token. It is a
    -- `Lean_value.t` otherwise. A token stays a token, also where LCNF
    -- erases the parameter: it is never a `Lean_value.erased` (see
    -- `Ty.describe`). A parameter that LCNF erases and that the translation
    -- has not found to be erased could stand for a proof. It keeps the type
    -- of the translation, as a proof does.
    let dom :=
      if dom matches .proof then dom
      else if dom.isErased && !(p.type.isErased || p.type.isVoid) then .obj
      else dom
    (fixParams cod ps).map (.arrow dom ·)
  | _ :: _, _ => none

/-- The type of the value in the module block for a declaration, given the
translation of its Lean type. -/
def valTy (ty : Ty) (d : Decl .impure) : Ty :=
  match fixParams ty d.params.toList with
  | some ty => ty
  | none => d.params.foldr (fun _ ty => .arrow .obj ty) .obj

/-- Whether a name is in the namespace of an instance, as are the functions
defined by deriving handlers. -/
def isInstanceAux (env : Environment) : Name → Bool
  | .str p _ | .num p _ => Meta.isInstanceCore env p || isInstanceAux env p
  | .anonymous => false

/-- Whether a declaration was defined by the user, as opposed to an auxiliary
declaration generated by Lean, and is not marked `unsafe`. The type of an
unsafe declaration does not constrain what its value can do (see
`unsafeCast`). -/
def isUserDecl (n : Name) : CoreM Bool := do
  let env ← getEnv
  if n.isInternal || isPrivateName n || isInstanceAux env n then return false
  if isAuxRecursor env n || isNoConfusion env n || isRecCore env n then
    return false
  if Meta.isMatcherCore env n then return false
  let some info := env.find? n | return false
  unless info matches .defnInfo _ | .opaqueInfo _ do return false
  if info.isUnsafe then return false
  return (← findDeclarationRanges? n).isSome

/-- Whether a declaration has a value in the unit, either because it has code
or because it is a constant computed by an `initialize` action. -/
def hasValue (n : Name) : CoreM Bool := do
  let some d ← getMonoDecl? n | return false
  if d.value matches .code _ then return true
  return d.params.isEmpty && (← initFn? n).isSome

/-- The declaration compiled in place of one marked `implemented_by`, if the
interface can present it under the name of the latter. This requires the
implementation to belong to the same module and to have a value in the unit
(see `hasValue`). The interface must also have no value for the
implementation under its own name, as it always has for `main` (see
`selectRoots`). -/
def implementation? (modIdx : ModuleIdx) (n : Name) : CoreM (Option Name) := do
  let env ← getEnv
  let some impl := getImplementedBy? env n | return none
  if env.getModuleIdxFor? impl != some modIdx then return none
  if impl == `main || (← isUserDecl impl) || !(← hasValue impl) then
    return none
  return some impl

/-- A declaration for which the interface of a module has a value. -/
structure Root where
  /-- The declaration in the code of the unit. -/
  decl : Name
  /-- The Lean declaration under whose name the value is presented: either
  `decl` or the declaration that `decl` implements. -/
  name : Name
  /-- The translation of the Lean type of `name`. -/
  ty : Ty
  /-- The Lean names of the binders of the type of `name` that have type
  variables, in order. -/
  binders : Array Name

/-- How a program runs the value for the declaration `main` in an interface,
as determined by its type there. The result is `args` if the value takes the
command line and `no-args` otherwise, followed by `exit-code` if it returns
the exit status of the program and `no-exit-code` if it returns nothing. Lean
only accepts a `main` of one of these four types. -/
def entryPoint (ty : Ty) : String :=
  let spine := ty.spine
  let args := if spine.length > 2 then "args" else "no-args"
  let exitCode :=
    match spine.getLast? with
    | some (.result (.con "uint32" []) _) => "exit-code"
    | _ => "no-exit-code"
  s!"{args} {exitCode}"

/-- The declarations of a module for which its interface has values, with the
translations of their Lean types. These are the user's declarations that have
values, except for instances whose types cannot be described, together with
`main`. A declaration that takes a proof is not among them: its code relies
on the proof, and OxCaml code has none to pass (see `toTy`). Since a program
runs `main`, it is included even if it is `unsafe` or has no source range
(for example because a metaprogram generated it). For a declaration marked
`implemented_by`, the value is that of its implementation.
A type variable that the translation of a type loses becomes `Lean_value.t`
throughout that type (see `lose` and `Ty.settle`). The types of the module
are declared first (see `declareTypes`), so that the interfaces of other
units can refer to them. -/
def selectRoots (modIdx : ModuleIdx) : CoreM (Array Root × MliState) := do
  let env ← getEnv
  let mut candidates : Array (Name × Name) := #[]
  let mut implementations : NameSet := {}
  for n in moduleConstants env modIdx do
    if env.getModuleIdxFor? n == some modIdx then
      if n == `main || (← isUserDecl n) then
        if ← hasValue n then candidates := candidates.push (n, n)
        else if let some impl ← implementation? modIdx n then
          -- The candidates are sorted below, so the first name wins
          -- regardless of the order here.
          candidates := candidates.push (n, impl)
  candidates := candidates.qsort fun a b => Name.lt a.1 b.1
  let mut roots := #[]
  let mut mliState : MliState := {}
  let declare := (declareTypes modIdx).run { modIdx } |>.run mliState
  let ((), mliState') ← declare.run'
  mliState := mliState'
  for (n, decl) in candidates do
    if implementations.contains decl then continue
    let some info := env.find? n | continue
    let act := (withLost (toTy info.type)).run { modIdx, bind := true }
      |>.run { mliState with binders := #[] }
    let ((ty, lost), mliState') ← translating modIdx n act.run'
    let ty := ty.settle lost
    if ty.isErased || (Meta.isInstanceCore env n && ty.hasObj) then continue
    if mliState'.takesProof then continue
    mliState := mliState'
    if decl != n then implementations := implementations.insert decl
    roots := roots.push { decl, name := n, ty, binders := mliState'.binders }
  return (roots, mliState)

/-- The description of the interface of a module, given the state of its
translation and its values in the order of the interface, each with the
binders of its type variables. The grammar is at the head of this file. -/
def describeInterface (modName : Name) (state : MliState)
    (vals : Array (Name × Array Name × Ty)) : String :=
  let values := vals.map fun (n, binders, ty) =>
    -- The binders only serve to name the type variables of the type.
    let binders := if ty.hasVars then binders else #[]
    Sexp.form "value" #[.name n, .list (binders.map .name), ty.describe]
  let head := #[.atom "interface", .name modName]
  (Sexp.block head (state.datas ++ values)).render

end LcnfInterface
