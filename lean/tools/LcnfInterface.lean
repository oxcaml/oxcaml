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
The OxCaml interface of a Lean module, which LcnfExport.lean writes beside the
module's code.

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
explicit conversion (see `Ty.print` and `Ty.settle`).

Compiled Lean code relies in the same way on a function being pure. It may
call the function once where the source calls it twice, and it uses a proof
about the result of one call for the result of another. An OxCaml function
can have effects, and an action of `IO` is an OxCaml function too. A
function that OxCaml code supplies, and that is not an action, therefore
has the type `Lean_value.unchecked_pure`, which also requires an explicit
conversion. A type that has a field of such a type is private.

The choices made here also determine the shape of the unit. The declarations
that have values in the interface are the roots of the unit. The units whose
types the interface names are among the dependencies of the unit. The type of
`main` in the interface determines how a program runs it.
-/

open Lean Compiler LCNF

namespace LcnfInterface

/-- The name of the OxCaml compilation unit for a Lean module. This consists of
the components of the module name separated by double underscores, as Dune
names the modules of a library. For example, `Init.Data.List.Basic` becomes
`Init__Data__List__Basic`. -/
def unitName (modName : Name) : String :=
  ("__".intercalate
    (modName.components.map (·.toString (escape := false)))).capitalize

/-- The module and unit that provide a constant, if the constant is not
compiled with the current module. -/
def foreignUnit? (n : Name) : CoreM (Option (ModuleIdx × String)) := do
  let env ← getEnv
  let some idx := env.getModuleIdxFor? n | return none
  let some modName := env.header.moduleNames[idx]? | return none
  return some (idx, unitName modName)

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

/-- OxCaml types. -/
inductive Ty where
  | var (name : String)
  /-- A type of OxCaml or of the runtime, applied to its arguments. A type
  that has arguments is covariant in them, and its values are immutable:
  `list`, `option`, and the arrays, thunks and tasks of `Lean_types`. -/
  | con (name : String) (args : List Ty)
  /-- A type that an interface declares, applied to its arguments. It can
  be contravariant or invariant in them, as `IO.Ref` is (see
  `Ty.settle`). -/
  | declared (name : String) (args : List Ty)
  /-- An unboxed float, the type of a field of type `Float` that is stored
  unboxed. -/
  | unboxedFloat
  | result (ok error : Ty)
  | arrow (dom cod : Ty)
  | tuple (tys : List Ty)
  /-- Types, proofs and other terms that are erased at run time. OxCaml
  callers pass `()` for them. -/
  | erased
  /-- Proofs, which are erased at run time as well. OxCaml code that had to
  supply one would pass `()`, so no type that OxCaml code can supply
  contains this one (see `toTy`). -/
  | proof
  /-- The token of the state of `IO`, which is passed as `()` and never
  stored. The value of a declaration also takes the token of any other
  state of `ST` at this type (see `fixParams`). -/
  | void
  | obj
  deriving Inhabited

def paren (b : Bool) (s : String) : String := if b then s!"({s})" else s

/-- The parameter types and the result type of a function type. -/
def Ty.spine : Ty → List Ty
  | .arrow a b => a :: b.spine
  | ty => [ty]

/-- The parameters and the result of an action of `IO`, `BaseIO` or `EIO`,
or of a function that returns one once it has its parameters, as `α → IO β`
does. The parameters are those that precede the token of the state of `IO`.
A function type that is not of this form is the type of a pure function. So
is a function type that takes a type, such as `∀ σ, ST σ α`, and an action
of `ST σ` for a state other than that of `IO`, whose token is not
`Ty.void` (see `toTy`): pure Lean code can run such an action. -/
def Ty.action? : Ty → Option (List Ty × Ty)
  | .arrow .erased _ => none
  | .arrow .void value => some ([], value)
  | .arrow dom cod =>
    cod.action?.map fun (params, value) => (dom :: params, value)
  | _ => none

/-- `prec` is 0 where an arrow may appear, 1 where a tuple may appear, and 2
otherwise.

`supplied` is whether OxCaml code supplies the values of the type to Lean
code, as opposed to Lean code supplying them to OxCaml code. Lean code
supplies the value of a declaration. In a function type, whoever supplies
the function supplies its result, and the other side supplies its argument.
The parts of a tuple, a list, an option, an array, a thunk, a task and a
result of `IO` are supplied as the whole is. A value that has no OxCaml
type is a `Lean_value.t` where Lean code supplies it, and a
`Lean_value.unchecked` where OxCaml code does. A pure function that OxCaml
code supplies is a `Lean_value.unchecked_pure` (see `Ty.action?`). An
action that OxCaml code supplies, and any function that Lean code supplies,
is an OxCaml function. The argument of a declared type never contains a
`Lean_value.t` or the type of a pure function (see `Ty.settle`). -/
partial def Ty.print (prec : Nat) (supplied : Bool := false) : Ty → String
  | .var n => "'" ++ n
  | .con n [] | .declared n [] => n
  | .con n [a] | .declared n [a] => s!"{a.print 2 supplied} {n}"
  | .con n as | .declared n as =>
    s!"({", ".intercalate (as.map (·.print 0 supplied))}) {n}"
  | .unboxedFloat => "float#"
  | .result ok error =>
    s!"({ok.print 0 supplied}, {error.print 0 supplied}) result"
  | ty@(.arrow a b) =>
    if supplied && ty.action?.isNone then
      let spine := ty.spine
      let parts :=
        spine.mapIdx fun i ty => ty.print 1 (i + 1 == spine.length)
      s!"({" -> ".intercalate parts}) Lean_value.unchecked_pure"
    else paren (prec > 0) s!"{a.print 1 !supplied} -> {b.print 0 supplied}"
  | .tuple ts =>
    paren (prec > 1) (" * ".intercalate (ts.map (·.print 2 supplied)))
  | .erased | .proof | .void => "unit"
  | .obj => if supplied then "Lean_value.unchecked" else "Lean_value.t"

partial def Ty.hasObj : Ty → Bool
  | .obj => true
  | .con _ as | .declared _ as | .tuple as => as.any hasObj
  | .arrow a b | .result a b => a.hasObj || b.hasObj
  | .var _ | .unboxedFloat | .erased | .proof | .void => false

def Ty.isErased : Ty → Bool
  | .erased | .proof | .void => true
  | _ => false

partial def Ty.hasVar (v : String) : Ty → Bool
  | .var w => v == w
  | .con _ as | .declared _ as | .tuple as => as.any (hasVar v)
  | .arrow a b | .result a b => a.hasVar v || b.hasVar v
  | .unboxedFloat | .erased | .proof | .void | .obj => false

/-- Whether a type contains the type of a pure function (see
`Ty.action?`). -/
partial def Ty.hasPure : Ty → Bool
  | ty@(.arrow ..) =>
    match ty.action? with
    | some (params, value) => params.any hasPure || value.hasPure
    | none => true
  | .con _ as | .declared _ as | .tuple as => as.any hasPure
  | .result a b => a.hasPure || b.hasPure
  | .var _ | .unboxedFloat | .erased | .proof | .void | .obj => false

/-- `vars`, with the type variables that occur in a type. -/
partial def Ty.addVars (vars : Std.HashSet String) : Ty → Std.HashSet String
  | .var v => vars.insert v
  | .con _ as | .declared _ as | .tuple as => as.foldl addVars vars
  | .arrow a b | .result a b => b.addVars (a.addVars vars)
  | .unboxedFloat | .erased | .proof | .void | .obj => vars

/-- One step of `Ty.settle`. The state is the set of lost type variables.
The step adds the type variables of each application that it replaces. -/
partial def Ty.without : Ty → StateM (Std.HashSet String) Ty
  | .var v => return if (← get).contains v then .obj else .var v
  | .con n as => return .con n (← as.mapM without)
  | .declared n as => do
    let as ← as.mapM without
    unless as.any fun a => a.hasObj || a.hasPure do return .declared n as
    modify fun lost => as.foldl addVars lost
    return .obj
  | .arrow a b => return .arrow (← a.without) (← b.without)
  | .result a b => return .result (← a.without) (← b.without)
  | .tuple ts => return .tuple (← ts.mapM without)
  | ty => return ty

/-- A type with `Lean_value.t` in place of the lost type variables, and in
place of each application of a declared type to an argument that contains
`Lean_value.t` or the type of a pure function.

`Ty.print` decides from the position of a `Lean_value.t` whether Lean code
or OxCaml code supplies its values. Inside the argument of a declared type
the position does not determine this. OxCaml code both reads and writes an
`IO.Ref (Fin 3)`, for example, through Lean functions that are polymorphic
in the type of its contents. Printed as a reference to a `Lean_value.t`,
it would accept a `Fin 9` from OxCaml code. Printed as a reference to a
`Lean_value.unchecked`, it would return to OxCaml code a value that every
Lean function accepts. The application is therefore `Lean_value.t` as a
whole. OxCaml code can then only pass it back, through the explicit
conversion. The same holds for an `IO.Ref (Nat → Nat)`, to which OxCaml
code could write a function that is not pure.

The type variables that occur in a replaced application are lost in turn
(see `lose`), so the replacement is repeated until no further variable is
lost. -/
partial def Ty.settle (lost : Std.HashSet String) (ty : Ty) : Ty :=
  let (settled, lost') := ty.without.run lost
  if lost'.size == lost.size then settled else ty.settle lost'

/-- `Ty.settle` for the types of the fields of a type, with the type
variables that are lost in the end. -/
partial def Ty.settleAll (lost : Std.HashSet String) (tys : Array Ty) :
    Array Ty × Std.HashSet String :=
  let (settled, lost') := (tys.mapM Ty.without).run lost
  if lost'.size == lost.size then (settled, lost) else settleAll lost' tys

/-- A type with the given types in place of type variables. -/
partial def Ty.subst (tys : List (String × Ty)) : Ty → Ty
  | .var v => (tys.lookup v).getD (.var v)
  | .con n as => .con n (as.map (·.subst tys))
  | .declared n as => .declared n (as.map (·.subst tys))
  | .arrow a b => .arrow (a.subst tys) (b.subst tys)
  | .result a b => .result (a.subst tys) (b.subst tys)
  | .tuple ts => .tuple (ts.map (·.subst tys))
  | ty => ty

/-- The keywords of OxCaml (`all_keywords` in parsing/lexer.mll), and a few
keywords of earlier versions. -/
def keywords : List String :=
  ["addr_", "addr_imm_", "and", "as", "asr", "assert", "begin", "borrow_",
   "class", "constraint", "deref_", "do", "done", "downto", "effect", "else",
   "end", "exception", "exclave_", "external", "false", "for", "fun",
   "function", "functor", "global_", "if", "implies_", "in", "include",
   "inherit", "initializer", "kind_", "kind_abbrev_", "kind_of_", "land",
   "law_", "layout_", "lazy", "let", "local_", "lor", "lsl", "lsr", "lxor",
   "match", "method", "mod", "module", "mutable", "new", "nonrec", "object",
   "of", "once_", "open", "or", "overwrite_", "poly_", "private", "rec",
   "repr_", "sig", "stack_", "struct", "then", "to", "true", "try", "type",
   "unique_", "val", "virtual", "when", "while", "with"]

/-- Names of OxCaml types that the generated types must not shadow. These
include every type that an interface names without a module, since a type of
the same name declared earlier in the interface would replace it. They also
include the types of unboxed constructor fields (see `scalarTy`), for which a
type declared in their place would also indicate that the field holds a
pointer. -/
def reservedTypes : List String :=
  ["array", "bool", "bytes", "char", "exn", "float", "float32", "float32_u",
   "floatarray", "iarray", "int", "int8", "int16", "int32", "int64",
   "int64_u", "lazy_t", "list", "nativeint", "nativeint_u", "option",
   "or_null", "result", "string", "unit"]

/-- Converts camel case to snake case and replaces the characters that cannot
appear in an OxCaml identifier. -/
def snake (s : String) : String := Id.run do
  let mut out := ""
  let mut prevLower := false
  for c in s.toList do
    if c.isUpper then
      if prevLower then out := out.push '_'
      out := out.push c.toLower
    else if c.isLower || c.isDigit || c == '_' || c == '\'' then
      out := out.push c
    else if c == '?' then out := out ++ "_opt"
    else if c == '!' then out := out ++ "_exn"
    else if c == '.' then out := out.push '_'
    else out := out ++ "_u" ++ String.ofList (Nat.toDigits 16 c.toNat)
    prevLower := c.isLower || c.isDigit
  return out

def nameParts : Name → List String
  | .anonymous => []
  | .str p s => nameParts p ++ [s]
  | .num p n => nameParts p ++ [toString n]

/-- A lowercase OxCaml identifier for a Lean name. -/
def lowerIdent (reserved : List String) (n : Name) : String :=
  let s := "_".intercalate ((nameParts n.eraseMacroScopes).map snake)
  let s := if s.isEmpty || s == "_" || !(s.front.isLower || s.front == '_')
    then "x" ++ s else s
  if reserved.contains s then s ++ "_" else s

/-- `s` if it is an uppercase OxCaml identifier, otherwise `s` prefixed with
`C`. -/
def capitalIdent (s : String) : String :=
  if s.front.isUpper then s else "C" ++ s

def upperIdent (n : Name) : String :=
  let s := lowerIdent [] n
  if s.front.isLower then s.capitalize else capitalIdent s

/-- `s`, or `s` with the first numeric suffix that makes `used` false. -/
def fresh (used : String → Bool) (s : String) : String := Id.run do
  if !used s then return s
  let mut i := 2
  while used s!"{s}_{i}" do i := i + 1
  return s!"{s}_{i}"

/-- A different identifier for each item. An item has the identifier
`wanted` if no other item wants it, or if `keeps` it. Otherwise it has the
identifier `other`, which must differ from those of all the other items.

The identifier of an item therefore depends on the item, and on whether
other items want the same identifier, but not on the order of the items. A
new declaration then cannot silently take the identifier of an existing
one, unless it `keeps` it. -/
def distinct (items : Array α) (wanted other : α → String)
    (keeps : α → Bool := fun _ => false) : Array String :=
  let count : Std.HashMap String Nat := items.foldl (init := {}) fun m item =>
    m.alter (wanted item) fun n => some (n.getD 0 + 1)
  items.map fun item =>
    if count[wanted item]? == some 1 || keeps item then wanted item
    else other item

/-- `distinct` for Lean names. Of the names for which `ident` returns the
same identifier, the name that is spelt as that identifier keeps it. The
others have the identifier followed by `_Lean_` and their own Lean name, as
Lean writes it in the names of C functions (`Name.mangle`). `ident` returns
identifiers that have no capital letter after their first character, so an
identifier with `_Lean_` differs from all of them. -/
def distinctIdents (ident : Name → String) (names : Array Name) :
    Array String :=
  distinct names ident (fun n => s!"{ident n}_Lean_{n.mangle ""}")
    (fun n => n.toString (escape := false) == ident n)

def tyVarName (used : String → Bool) (n : Name) : String :=
  let greek := [('α', "a"), ('β', "b"), ('γ', "c"), ('δ', "d"), ('ε', "e"),
    ('σ', "s"), ('τ', "t"), ('ι', "i"), ('κ', "k"), ('μ', "m"),
    ('ρ', "r"), ('φ', "f"), ('ψ', "p"), ('ω', "w")]
  let s := n.eraseMacroScopes.toString (escape := false)
  let s := String.join (s.toList.map fun c =>
    match greek.lookup c with
    | some g => g
    | none => String.singleton c)
  let s :=
    String.ofList ((snake s).toList.filter fun c => c.isAlphanum || c == '_')
  let s := if s.isEmpty || !s.front.isLower then "t" ++ s else s
  fresh used (if keywords.contains s then s ++ "_" else s)

/-- An inductive type that the interface of its module can declare. `vars`
has the name of the OxCaml type parameter for each parameter of the
inductive type, all of which are types (see `hasOnlyTypeParams`). -/
structure TypeEntry where
  name : String
  vars : Array String

/-- The only relevant field of a structure that OxCaml code may build from
that field (see `keepsParams`). -/
structure TrivialField where
  /-- The names of the OxCaml type parameters of the structure. -/
  vars : Array String
  /-- The type of the field, in terms of `vars`. -/
  ty : Ty
  /-- The modules of the units that `ty` names. -/
  modules : Std.HashSet Nat

structure MliState where
  /-- The types of the module that the interface declares. -/
  types : Std.HashMap Name TypeEntry := {}
  /-- Declarations of variants, records and abstract types, which form one
  recursive group. -/
  datas : Array String := #[]
  /-- The types that the interfaces of the other loaded units can declare. -/
  foreign : Std.HashMap Name TypeEntry := {}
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
  lost : Std.HashSet String := {}
  /-- Whether a parameter on the spine of the type of the declaration being
  translated is a proof (see `toTy`). -/
  takesProof : Bool := false

structure MliContext where
  modIdx : ModuleIdx
  /-- The type variables in scope. -/
  vars : List (FVarId × String) := []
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
that has no OxCaml type, or a pure function. What the typed interface may
export is the decision D1 of LEAN-KNOWN-ISSUES.md, which has the counts of
the types and values of `Init`, `Std` and `Lean` that this changes. -/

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

def typeParams (vars : Array String) : String :=
  match vars.toList with
  | [] => ""
  | [v] => s!"'{v} "
  | vs => s!"({", ".intercalate (vs.map ("'" ++ ·))}) "

/-- The OxCaml type parameters of an inductive type: one for each of its
parameters, which are all types (see `hasOnlyTypeParams`). -/
def typeVars (info : InductiveVal) : MetaM (Array String) :=
  Meta.forallBoundedTelescope info.type (some info.numParams) fun ps _ => do
    let mut vars : Array String := #[]
    for p in ps do
      vars := vars.push (tyVarName vars.contains (← p.fvarId!.getUserName))
    return vars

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

/-- The types of `declaredTypes`, with the names under which the interface
of the module can declare them. The interfaces of other units refer to them
by these names. -/
def declaredTypeNames (modIdx : ModuleIdx) :
    CoreM (Array (Name × InductiveVal × Option TrivialStructureInfo × String))
    := do
  let types ← declaredTypes modIdx
  let names :=
    distinctIdents (lowerIdent (keywords ++ reservedTypes)) (types.map (·.1))
  return types.zipWith (fun (n, info, trivial) name => (n, info, trivial, name))
    names

/-- Records the types that the interface of another unit can declare. -/
def loadForeignTypes (modIdx : ModuleIdx) (unit : String) : TyM Unit := do
  if (← get).loaded.contains modIdx.toNat then return
  let mut entries := #[]
  for (n, info, _, name) in ← declaredTypeNames modIdx do
    entries :=
      entries.push (n, { name := s!"{unit}.{name}", vars := ← typeVars info })
  modify fun s =>
    { s with
      loaded := s.loaded.insert modIdx.toNat
      foreign := entries.foldl (fun m (n, e) => m.insert n e) s.foreign }

/-- Declares a type of the module under `name`. -/
def registerType (n : Name) (info : InductiveVal) (name : String) :
    TyM TypeEntry := do
  let entry := { name, vars := ← typeVars info }
  modify fun s => { s with types := s.types.insert n entry }
  return entry

/-- The OxCaml type of an unboxed constructor field. Such fields are stored
unboxed, after the others. The names used here are in `reservedTypes`, as are
`float` and `int`, of which `float#` and `int#` are the unboxed versions. -/
def scalarTy (type : Expr) : Ty :=
  match type with
  | .const ``UInt64 _ => .con "int64_u" []
  | .const ``USize _ => .con "nativeint_u" []
  | .const ``Float _ => .unboxedFloat
  | .const ``Float32 _ => .con "float32_u" []
  | _ => .con "int#" []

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
  | .con "int64_u" [], .con "int64" [] => true
  | .con "nativeint_u" [], .con "nativeint" [] => true
  | .unboxedFloat, .con "float" [] => true
  | .con "float32_u" [], .con "float32" [] => true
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
def withLost (act : TyM α) : TyM (α × Std.HashSet String) := do
  let outer := (← get).lost
  modify fun s => { s with lost := {} }
  let result ← act
  let lost := (← get).lost
  modify fun s => { s with lost := outer }
  return (result, lost)

mutual

/-- The OxCaml type of the values of a Lean type. -/
partial def toTy (type : Expr) : TyM Ty := do
  if ← Meta.isProp type then return .proof
  let type ← whnfEta type
  match type with
  | .sort _ => return .erased
  | .forallE n d b bi =>
    let dom ← withReader (fun c => { c with bind := false }) (toTy d)
    let ctx ← read
    let bindVar ← pure ctx.bind <&&> isTypeBinder d
    Meta.withLocalDecl n bi d fun x => do
      let used s := ctx.vars.any (·.2 == s)
      let vars :=
        if bindVar then (x.fvarId!, tyVarName used n) :: ctx.vars else ctx.vars
      -- As in `toMonoType`, functions returning something erased are erased.
      match ← withReader (fun c => { c with vars })
          (toTy (b.instantiate1 x)) with
      | .erased => return .erased
      | .proof => return .proof
      | cod =>
        -- A function that takes a proof relies on it, and OxCaml code would
        -- pass `()`. Such a function has no OxCaml type. The domain is a
        -- proposition, or a structure that contains nothing else at these
        -- arguments, such as `PLift p`.
        if dom matches .proof then
          if ctx.bind then modify fun s => { s with takesProof := true }
          else
            lose type
            return .obj
        return .arrow dom cod
  -- The token of the state of `ST` and `EST`. A function that takes it is
  -- an action only where the state is that of `IO`. Pure Lean code can run
  -- an action of `ST σ` for any other state `σ`, with a token that
  -- `ST.Internal.Void.mk` creates from a value of `σ`, as `runST` does. A
  -- function that takes such a token is therefore a pure function (see
  -- `Ty.action?`).
  | .proj ``Subtype 0 (.app (.const ``ST.Internal.Void.nonemptyType _) σ) =>
    match ← whnfEta σ with
    | .proj ``Subtype 0 (.const ``IO.RealWorld.nonemptyType _) => return .void
    | _ => return .erased
  -- `IO.RealWorld`, which only occurs as the type of the state of `IO`. No
  -- value has this type at run time.
  | .proj ``Subtype 0 (.const ``IO.RealWorld.nonemptyType _) =>
    return .con "unit" []
  | _ =>
    match type.getAppFn with
    | .const c us =>
      -- A type argument that is a sort or a family of types stands for
      -- values that are erased at run time. `unit` in its place would be the
      -- argument for every sort and every family, and for `Unit` as well.
      -- Two Lean types that differ in such an argument would then be one
      -- OxCaml type. The application therefore has no OxCaml type.
      let ty ← constTy c us type.getAppArgs
      let args := match ty with
        | .con _ args | .declared _ args | .tuple args => args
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

partial def constTy (c : Name) (us : List Level) (args : Array Expr) :
    TyM Ty := do
  -- An argument that is a proposition stands for proofs, which OxCaml code
  -- cannot supply.
  let arg (i : Nat) : TyM Ty := do
    match ← withReader (fun c => { c with bind := false }) (toTy args[i]!) with
    | .proof => return .obj
    | ty => return ty
  let lost : TyM Ty := do
    args.forM lose
    return .obj
  -- The types of this table are listed in `tableTypes`.
  match c, args.size with
  | ``Nat, 0 => return .con "Lean_types.Nat.t" []
  | ``Int, 0 => return .con "Lean_types.Int.t" []
  | ``Char, 0 => return .con "Lean_types.Char.t" []
  | ``ByteArray, 0 => return .con "Lean_types.Byte_array.t" []
  | ``FloatArray, 0 => return .con "Lean_types.Float_array.t" []
  | ``String, 0 => return .con "string" []
  -- An integer of at most 32 bits is an immediate. Its type is abstract,
  -- since an OxCaml `int` has more values. A signed integer is a structure
  -- that contains the unsigned integer with the same bits, which is not the
  -- number that OxCaml code would write.
  | ``UInt8, 0 => return .con "Lean_types.Uint8.t" []
  | ``UInt16, 0 => return .con "Lean_types.Uint16.t" []
  | ``UInt32, 0 => return .con "Lean_types.Uint32.t" []
  | ``Int8, 0 => return .con "Lean_types.Int8.t" []
  | ``Int16, 0 => return .con "Lean_types.Int16.t" []
  | ``Int32, 0 => return .con "Lean_types.Int32.t" []
  | ``UInt64, 0 => return .con "int64" []
  | ``USize, 0 => return .con "nativeint" []
  | ``Float, 0 => return .con "float" []
  | ``Float32, 0 => return .con "float32" []
  | ``Bool, 0 => return .con "bool" []
  -- A decision of a proposition is represented as a `Bool`. Lean code that
  -- receives `true` relies on the proposition, so only Lean code may create
  -- a decision. The proposition is erased at run time, and is not lost.
  | ``Decidable, 1 => return .obj
  | ``PUnit, 0 => return .con "unit" []
  | ``Array, 1 => return .con "Lean_types.Array.t" [← arg 0]
  | ``Thunk, 1 => return .con "Lean_types.Thunk.t" [← arg 0]
  | ``Task, 1 => return .con "Lean_types.Task.t" [← arg 0]
  | ``List, 1 => return .con "list" [← arg 0]
  | ``Option, 1 => return .con "option" [← arg 0]
  | ``Prod, 2 => return .tuple [← arg 0, ← arg 1]
  -- The results of `EST` (and hence `IO`) actions, and of `ST` (and hence
  -- `BaseIO`) actions. The type of the state is that of a token that is
  -- never stored.
  | ``EST.Out, 3 => return .result (← arg 2) (← arg 0)
  | ``ST.Out, 2 => arg 1
  | _, _ =>
  if isRuntimeBuiltinType c then return ← lost
  let some (.inductInfo info) := (← getEnv).find? c | return ← lost
  if info.numIndices != 0 || args.size != info.numParams || info.isUnsafe then
    return ← lost
  let typed ← hasOnlyTypeParams info
  let ctx ← read
  let inModule := (← getEnv).getModuleIdxFor? c == some ctx.modIdx
  -- The declaration of the type in the interface of its unit, with the
  -- module of that unit if it is another unit.
  let declared : TyM (Option (TypeEntry × Option Nat)) := do
    if inModule then return (← get).types[c]?.map (·, none)
    let some (idx, unit) ← foreignUnit? c | return none
    loadForeignTypes idx unit
    return (← get).foreign[c]?.map (·, some idx.toNat)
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
    let some (entry, foreignModule) ← declared | return ← lost
    let tys ← (List.range args.size).mapM arg
    if let some trivial := trivial then
      -- A structure with one relevant field that OxCaml code may build is
      -- the type of that field where, for these arguments, that type
      -- contains `Lean_value.t` or the type of a pure function. These are
      -- printed according to their positions (see `Ty.print`), so OxCaml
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
      if !props && !tys.any (·.isErased) then
        if let some field ← keepsParams c info trivial then
          let body := field.ty.subst (field.vars.toList.zip tys)
          if body.hasObj || body.hasPure then
            modify fun s =>
              { s with
                foreignModules :=
                  field.modules.fold (·.insert ·) s.foreignModules }
            return body
    -- A structure with one relevant field is otherwise named as the other
    -- types are. Lean represents its values by those of the field, but it
    -- is not the type of the field (see `trivialFields`).
    if let some idx := foreignModule then
      modify fun s => { s with foreignModules := s.foreignModules.insert idx }
    return .declared entry.name tys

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
the type variables of `entry`, with the type variables that it loses. The
type is settled, as the type of any field is (see `dataFields`). -/
partial def trivialBody (info : InductiveVal) (trivial : TrivialStructureInfo)
    (entry : TypeEntry) : TyM (Ty × Std.HashSet String) :=
  Meta.forallBoundedTelescope info.type (some info.numParams) fun ps _ => do
    let vars := (ps.zip entry.vars).toList.map fun (p, v) => (p.fvarId!, v)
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
  let vars ← typeVars info
  let (ty, lost) ← trivialBody info trivial { name := "", vars }
  let modules := (← get).foreignModules
  let kept := (← isConstructible info) && !ty.isErased && !ty.hasObj
    && vars.all fun v => ty.hasVar v && !lost.contains v
  let field := if kept then some { vars, ty, modules } else none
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
  if field.ty.hasPure then return false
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
partial def ctorFields (ctor : ConstructorVal) (entry : TypeEntry) :
    TyM (Array Ty × Bool) := do
  let layout ← getCtorLayout ctor.name
  let arity := ctor.numParams + ctor.numFields
  Meta.forallBoundedTelescope ctor.type (some arity) fun xs _ => do
    let vars := (xs.zip entry.vars).toList.map fun (p, v) => (p.fvarId!, v)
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
        let storage := .con "nativeint_u" []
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
contains the type of a pure function, since it could store a function that
is not pure.

The types of the fields are settled as the type of a value is (see
`Ty.settle`), so that a Lean type is the same OxCaml type in a field and
in a value. A declared type applied to the type of a pure function is then
`Lean_value.t` in a field too. OxCaml code could otherwise read the field
and write a function that is not pure into its value, through a Lean
function that is polymorphic in the argument of the declared type. The
type variables that this loses count as lost. -/
def dataFields (info : InductiveVal) (entry : TypeEntry) :
    TyM (Option (Array (ConstructorVal × Array Ty) × Bool)) := do
  let env ← getEnv
  if hasComputedFields env info.name then return none
  unless ← isConstructible info do return none
  let ((ctors, writable), lost) ← withLost do
    let mut ctors := #[]
    let mut writable := true
    for c in info.ctors do
      let some (.ctorInfo ctor) := env.find? c | continue
      let (tys, all) ← ctorFields ctor entry
      ctors := ctors.push (ctor, tys)
      writable := writable && all && !tys.any (·.hasPure)
    return (ctors, writable)
  if ctors.any fun (_, tys) => tys.any (·.hasObj) then return none
  let (tys, lost) := Ty.settleAll lost (ctors.flatMap (·.2))
  let mut settled := #[]
  let mut first := 0
  for (ctor, fields) in ctors do
    let last := first + fields.size
    settled := settled.push (ctor, tys.extract first last)
    first := last
  let kept := entry.vars.all fun v =>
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
Where the type of the field contains the type of a pure function, as for a
class with one method, the declaration is private, as for any type that has
such a field (see `dataFields`). The type of a value is then the type of
the field (see `constTy`). It only names the declaration where the field is
not the type of a pure function for the arguments given: `Callback α` with
the field `run : Nat → α` is named at `Callback (BaseIO Nat)`, whose field
is an action. OxCaml code obtains a value of that type from a Lean
function, since it cannot build a value of a private type. -/
def trivialFields (info : InductiveVal) (trivial : TrivialStructureInfo) :
    TyM (Option (Array (ConstructorVal × Array Ty) × Bool)) := do
  let some field ← keepsParams info.name info trivial | return none
  let some (.ctorInfo ctor) := (← getEnv).find? trivial.ctorName | return none
  modify fun s =>
    { s with
      foreignModules := field.modules.fold (·.insert ·) s.foreignModules }
  return some (#[(ctor, #[field.ty])], !field.ty.hasPure)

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

/-- The right-hand side of the declaration of a record type. -/
def recordBody (info : InductiveVal) (ctor : ConstructorVal) (tys : Array Ty) :
    CoreM String := do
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
  let names :=
    distinctIdents (lowerIdent keywords) ((fields.qsort (·.1 < ·.1)).map (·.2))
  let mut out := " {"
  for name in names, ty in tys do
    out := out ++ s!"\n  {name} : {ty.print 0};"
  return out ++ "\n}"

/-- The names of the constructors of a variant. A constructor is named after
the last component of its Lean name. Constructors of different types can
have the same name, as the fields of different records can: OxCaml tells
them apart by their types. -/
def ctorNames (ctors : Array Name) : Array String :=
  let short (ctor : Name) :=
    -- The name of a constructor generated by a macro ends with a number.
    let last := match ctor.eraseMacroScopes with
      | .str _ s => s
      | .num _ i => toString i
      | .anonymous => ""
    upperIdent (.str .anonymous last)
  distinct ctors short fun ctor => s!"{short ctor}_Lean_{ctor.mangle ""}"

/-- Declares the types of the module (see `declaredTypes`). -/
def declareTypes (modIdx : ModuleIdx) : TyM Unit := do
  let env ← getEnv
  -- The types can refer to each other, so all of them are registered before
  -- any field is translated.
  let mut datas := #[]
  for (n, info, trivial, name) in ← declaredTypeNames modIdx do
    datas := datas.push
      (info, trivial, ← translating modIdx n (registerType n info name))
  for (info, trivial, entry) in datas do translating modIdx info.name do
    let lhs := s!"{typeParams entry.vars}{entry.name}"
    let fields ← match trivial with
      | some trivial => trivialFields info trivial
      | none => dataFields info entry
    let decl ←
      match fields with
      | none => pure lhs
      | some (ctors, writable) =>
        -- OxCaml code could store, in an unboxed field, a number that is
        -- not a value of the Lean type of the field, and a function that is
        -- not pure in a field whose type is that of a pure function. A
        -- type that has such a field is therefore private: OxCaml code
        -- reads its values, and only Lean code builds them. Its fields are
        -- printed as Lean code supplies them.
        let lhs := if writable then s!"{lhs} =" else s!"{lhs} = private"
        if isRecord env info ctors then
          pure s!"{lhs}{← recordBody info ctors[0]!.1 ctors[0]!.2}"
        else if ctors.isEmpty then pure s!"{lhs} |"
        else
          let names := ctorNames (ctors.map (·.1.name))
          let alts := (names.zip ctors).map fun (name, _, tys) =>
            let fields := " * ".intercalate (tys.toList.map (·.print 2))
            s!"\n  | {name}" ++ (if tys.isEmpty then "" else " of " ++ fields)
          pure s!"{lhs}{String.join alts.toList}"
    let unboxed := trivial.isSome && fields.isSome
    let decl := if unboxed then decl ++ " [@@unboxed]" else decl
    modify fun s => { s with datas := s.datas.push decl }

/-- Makes the type of a declaration agree with its parameters in LCNF, which
are the arguments that its closure takes. -/
def fixParams (ty : Ty) (ps : List (Param .impure)) : Option Ty :=
  match ps, ty with
  | [], ty => some ty
  | p :: ps, .arrow dom cod =>
    -- A parameter that LCNF erases is `unit` only where the translation of
    -- its type has also found it to be a type or a family. Otherwise it
    -- could stand for a proof, and it keeps the type of the translation.
    let dom :=
      if p.type.isErased && dom.isErased then .erased
      else if p.type.isVoid then .void
      else if dom.isErased then .obj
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

/-- A name for use in a comment of the interface. OxCaml lexes string literals
in comments, both quoted (`{id|...|id}`) and ordinary ones, and ends a comment
at `*)`. The characters that could start a string literal or end a comment
are therefore replaced. -/
def mliComment (n : Name) : String :=
  let s := n.toString (escape := false)
  String.ofList (s.toList.map fun c =>
    if c == '"' || c == '*' || c == '{' then '?' else c)

/-- The width beyond which the declaration of a value in an interface is
split over several lines. -/
def maxLineLength : Nat := 80

def valDecl (name : String) (ty : Ty) : String :=
  let line := s!"val {name} : {ty.print 0}"
  if line.length ≤ maxLineLength then line
  else
    -- OxCaml code supplies the parameters, and Lean code the result.
    let spine := ty.spine
    let parts := spine.mapIdx fun i ty => ty.print 1 (i + 1 < spine.length)
    s!"val {name} :\n  " ++ " ->\n  ".intercalate parts

/-- The names of the values of an interface, in order (see
`distinctIdents`). The declaration `main` is always named `main`, even if
another declaration, such as `Main`, would otherwise have had that name. A
program runs `main` under that name, and OxCaml code can also call it under
that name. -/
def valNames (vals : Array (Name × Ty)) : Array String :=
  distinctIdents (lowerIdent keywords) (vals.map (·.1))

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
    | some (.result (.con "Lean_types.Uint32.t" []) _) => "exit-code"
    | _ => "no-exit-code"
  s!"{args} {exitCode}"

def writeMli (modName : Name) (out : System.FilePath) (state : MliState)
    (vals : Array (Name × Ty)) : IO Unit := do
  let h ← IO.FS.Handle.mk out .write
  h.putStrLn s!"(* The Lean module {mliComment modName}: \
    interface generated by ocamlopt. Do not edit. *)"
  let mut keyword := "type"
  for d in state.datas do
    h.putStrLn s!"\n{keyword} {d}"
    keyword := "and"
  for (n, ty) in vals, name in valNames vals do
    h.putStrLn s!"\n(* {mliComment n} *)\n{valDecl name ty}"
  h.flush

/-- The declarations of a module for which its interface has values, with the
translations of their Lean types. These are the user's declarations that have
values, except for instances whose types cannot be described, together with
`main`. A declaration that takes a proof is not among them: its code relies
on the proof, and OxCaml code would pass `()` (see `toTy`). Since a program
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
      |>.run mliState
    let ((ty, lost), mliState') ← translating modIdx n act.run'
    let ty := ty.settle lost
    if ty.isErased || (Meta.isInstanceCore env n && ty.hasObj) then continue
    if mliState'.takesProof then continue
    mliState := mliState'
    if decl != n then implementations := implementations.insert decl
    roots := roots.push { decl, name := n, ty }
  return (roots, mliState)

/-!
### The description of the interface

The description of the interface of a module records what the translation
above decided: the types that the interface declares, in order, and the
values with their types. `ocamlopt` reads it, chooses the OxCaml names and
writes the interface (see `Lean_interface` in driver/lean). The description
is one s-expression, with a type or a value to a line:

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
description contains no OxCaml identifier.

The types come in the order of their declarations in the interface, where
they form one recursive group. A type that is `unboxed` is a structure that
Lean represents by its only field (see `trivialFields`).

`(var INDEX)` is the type variable of a parameter of the type, or of a
binder of the declaration, counted from zero. A tag names a built-in type
(see `builtinTags` and `Ty.describe`). `(declared MODULE NAME ...)` is the
type `NAME` that the interface of `MODULE` declares, applied to its
parameters. `arrow` lists the parameters of a function, then its result.

A value that has no OxCaml type is `object` where Lean code supplies it and
`unchecked` where OxCaml code supplies it. `(unchecked-pure (arrow ...))` is
a pure function that OxCaml code supplies (see `Ty.print`).
-/

open LcnfExport (Sexp)

/-- The tags of the built-in types of a description that are translated to
`Ty.con`, by the names that the translation gives them. -/
def builtinTags : List (String × String) :=
  [("Lean_types.Nat.t", "nat"), ("Lean_types.Int.t", "int"),
   ("Lean_types.Char.t", "char"), ("Lean_types.Byte_array.t", "byte-array"),
   ("Lean_types.Float_array.t", "float-array"), ("string", "string"),
   ("Lean_types.Uint8.t", "uint8"), ("Lean_types.Uint16.t", "uint16"),
   ("Lean_types.Uint32.t", "uint32"), ("Lean_types.Int8.t", "int8"),
   ("Lean_types.Int16.t", "int16"), ("Lean_types.Int32.t", "int32"),
   ("int64", "uint64"), ("nativeint", "usize"), ("float", "float"),
   ("float32", "float32"), ("bool", "bool"), ("unit", "unit"),
   ("Lean_types.Array.t", "array"), ("Lean_types.Thunk.t", "thunk"),
   ("Lean_types.Task.t", "task"), ("list", "list"), ("option", "option"),
   ("int64_u", "unboxed-uint64"), ("nativeint_u", "unboxed-usize"),
   ("float32_u", "unboxed-float32"), ("int#", "unboxed-small")]

/-- The module and the Lean name of each type that an interface can name,
by the name that the translation gives it (see `TypeEntry`). -/
abbrev DeclaredTypes := Std.HashMap String (Name × Name)

partial def Ty.hasVars : Ty → Bool
  | .var _ => true
  | .con _ as | .declared _ as | .tuple as => as.any hasVars
  | .arrow a b | .result a b => a.hasVars || b.hasVars
  | .unboxedFloat | .erased | .proof | .void | .obj => false

/-- The description of a type. `vars` contains the type variables in scope,
in the order of their binders. `supplied` is whether OxCaml code supplies
the values of the type, as for `Ty.print`, which this function follows. -/
partial def Ty.describe (declared : DeclaredTypes) (vars : Array String)
    (ty : Ty) (supplied : Bool := false) : CoreM Sexp := do
  let describe (ty : Ty) (supplied : Bool) : CoreM Sexp :=
    ty.describe declared vars supplied
  let apply (tag : String) (args : List Ty) : CoreM Sexp := do
    if args.isEmpty then return .atom tag
    return Sexp.form tag (← args.toArray.mapM (describe · supplied))
  match ty with
  | .var v =>
    let some index := vars.idxOf? v
      | throwError "the type variable '{v} has no binder"
    return Sexp.form "var" #[.num index]
  | .con name args =>
    let some tag := builtinTags.lookup name
      | throwError "the type {name} is not built in"
    apply tag args
  | .declared name args =>
    let some (modName, typeName) := declared[name]?
      | throwError "the type {name} is not declared"
    let args ← args.toArray.mapM (describe · supplied)
    return Sexp.form "declared" (#[.name modName, .name typeName] ++ args)
  | .unboxedFloat => return .atom "unboxed-float"
  | .result ok error => apply "result" [ok, error]
  | .arrow a b =>
    if supplied && ty.action?.isNone then
      let spine := ty.spine
      let parts ← spine.toArray.mapIdxM fun i ty =>
        describe ty (i + 1 == spine.length)
      return Sexp.form "unchecked-pure" #[Sexp.form "arrow" parts]
    -- The parameters of a function and its result are in one list.
    let a ← describe a !supplied
    match ← describe b supplied with
    | .list items =>
      match items[0]? with
      | some (.atom "arrow") =>
        return .list (#[.atom "arrow", a] ++ items.extract 1 items.size)
      | _ => return Sexp.form "arrow" #[a, .list items]
    | b => return Sexp.form "arrow" #[a, b]
  | .tuple tys => apply "tuple" tys
  | .erased | .proof | .void => return .atom "unit"
  | .obj => return .atom (if supplied then "unchecked" else "object")

/-- The Lean names of the parameters of an inductive type, in the order of
`typeVars`. -/
def typeParamNames (info : InductiveVal) : MetaM (Array Name) :=
  Meta.forallBoundedTelescope info.type (some info.numParams) fun ps _ =>
    ps.mapM (·.fvarId!.getUserName)

/-- The Lean names of the fields of a record type, in the order of the
fields of its blocks (see `recordBody`). -/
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

/-- The descriptions of the types of a module, in the order of their
declarations in the interface (see `declareTypes`). The state is that of
the translation of the module, in which every type is registered. -/
def describeTypes (modIdx : ModuleIdx) (declared : DeclaredTypes) :
    TyM (Array Sexp) := do
  let env ← getEnv
  let mut types := #[]
  for (n, info, trivial, _) in ← declaredTypeNames modIdx do
    let some entry := (← get).types[n]?
      | throwError "the type {n} is not registered"
    let describe (ty : Ty) : TyM Sexp := ty.describe declared entry.vars
    let fields ← match trivial with
      | some trivial => trivialFields info trivial
      | none => dataFields info entry
    let kind ←
      match fields with
      | none => pure (Sexp.atom "abstract")
      | some (ctors, writable) =>
        let marks :=
          #[Sexp.atom (if writable then "public" else "private")]
            ++ (if trivial.isSome then #[Sexp.atom "unboxed"] else #[])
        if isRecord env info ctors then
          let names ← recordFieldNames info ctors[0]!.1
          let fields ← (names.zip ctors[0]!.2).mapM fun (name, ty) =>
            return Sexp.list #[.name name, ← describe ty]
          pure (Sexp.form "record" (marks ++ fields))
        else
          let alts ← ctors.mapM fun (ctor, tys) =>
            return Sexp.list (#[.name ctor.name] ++ (← tys.mapM describe))
          pure (Sexp.form "variant" (marks ++ alts))
    let params := (← typeParamNames info).map Sexp.name
    types := types.push (Sexp.form "type" #[.name n, .list params, kind])
  return types

/-- The Lean names of the binders of the type of a declaration that have
type variables, in order. These are the binders of types on the spine of
the type (see `toTy`). -/
partial def typeBinders (type : Expr) : MetaM (Array Name) := do
  if ← Meta.isProp type then return #[]
  match ← whnfEta type with
  | .forallE n d b bi =>
    let binds ← isTypeBinder d
    Meta.withLocalDecl n bi d fun x => do
      let rest ← typeBinders (b.instantiate1 x)
      return if binds then #[n] ++ rest else rest
  | _ => return #[]

/-- The description of a value of an interface. The binders are only listed
if the type of the value has a type variable. -/
def describeValue (declared : DeclaredTypes) (n : Name) (ty : Ty) :
    CoreM Sexp := do
  let mut binders := #[]
  if ty.hasVars then
    let some info := (← getEnv).find? n
      | throwError "the declaration {n} has no type"
    binders ← (typeBinders info.type).run'
  let vars := binders.foldl (init := #[]) fun vars binder =>
    vars.push (tyVarName vars.contains binder)
  return Sexp.form "value"
    #[.name n, .list (binders.map .name), ← ty.describe declared vars]

/-- The description of the interface of a module, given the state of its
translation and its values in the order of the interface. -/
def describeInterface (modName : Name) (modIdx : ModuleIdx) (state : MliState)
    (vals : Array (Name × Ty)) : CoreM String := do
  let env ← getEnv
  let mut declared : DeclaredTypes := {}
  for (n, entry) in state.types do
    declared := declared.insert entry.name (modName, n)
  for (n, entry) in state.foreign do
    if let some idx := env.getModuleIdxFor? n then
      if let some foreignName := env.header.moduleNames[idx]? then
        declared := declared.insert entry.name (foreignName, n)
  let types ←
    ((describeTypes modIdx declared).run { modIdx } |>.run' state).run'
  let values ← vals.mapM fun (n, ty) => describeValue declared n ty
  let head := #[.atom "interface", .name modName]
  return (Sexp.block head (types ++ values)).render

end LcnfInterface
