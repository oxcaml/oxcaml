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

import LcnfExport.CastExceptions
import LcnfExport.ToSexp
import Lean

/-!
The check of the casts of a module.

OxCaml does not represent a Lean value as Lean does. A value that is built
at one type and read at a type with another representation is therefore read
wrongly. A program can only obtain such a value from a function that changes
the type of a value and that Lean's compiler erases (see `castFns`). The
check compares the representations of the two types of each application of
such a function, in the definitions of the module.

The comparison has three results (see `Rep.compare`). A cast between two
types whose representations are the same is accepted. A cast between two
types whose representations differ is rejected. If the two types cannot be
compared, an `unsafeCast` is rejected, and a cast by a proof of equality is
rejected only if the proof depends on `sorry`, on an axiom other than
Lean's three standard axioms or on an unsafe declaration: any other proof
that is written at the cast shows that the two types are equal. A
hypothesis is trusted (see `rejectedCast?`).

One rule governs the comparison. That two types have the same
representation is concluded from the representations of their arguments
only under a head whose representation depends on its arguments through
their representations alone: a function type, and an inductive type
without indices, for a type parameter that its constructors only store
(see `useOfParameter`). Under any other head, two applications are the same
only if their arguments are identical, and cannot be compared otherwise.
The other heads are a type variable, a function that computes a type, a
component of a record of types, an opaque constant and an inductive type
with indices. The same holds for a type parameter that a constructor
passes to one of these heads. A parameter that is a value is compared
through the types of the fields of the constructors, and a parameter that
is a family of types whose results the constructors store is compared
through the results of the family (see `repOf`).

Lean's compiler can replace a constant by another one. The check sees a
cast behind each of these replacements as follows.
- `@[implemented_by]` and `@[csimp]`: the declaration that is replaced has
  the type of its replacement, and is a cast if the replacement is one
  (`castFnOf`).
- `@[macro_inline]`, `@[inline]` and the other inlining of a definition:
  the check examines the term of each definition where it is declared, and
  not the code after inlining. A definition whose body only casts one of
  its parameters is itself a cast (`castFnOf`).
- An instance: its methods are definitions, and are examined where they
  are declared. A cast that is only reached through a dictionary is not
  followed to its uses.
- `@[extern]`, also where the exporter replaces it by the declaration
  that `@[export]` gives the same C name: not examined.

lean/doc/LEAN-SEMANTIC-DIFFERENCES.md defines "the same representation", and
lists the casts that the check accepts and those that it cannot detect.
-/

open Lean Meta

namespace LcnfExport

/-- The properties of a type on which the translator and the runtime rely
to read a value of the type. -/
inductive Rep where
  /-- The type of types or of proofs. Lean's compiler erases the value. -/
  | erased
  /-- A type of which Lean code can neither build nor inspect a value
  without a cast (see `opaque?`): the name of the opaque type, and its
  arguments that are not proofs, each as a `term`. -/
  | opaque (head : Name) (args : Array Rep)
  /-- A type of functions. -/
  | fn (dom cod : Rep)
  /-- An inductive type or a type of the runtime. For a type without
  indices, `args` has the type parameters that a field mentions: the
  representation of the argument for a parameter that the constructors
  only store (see `useOfParameter`), and the argument as a `term` for any
  other. A parameter that is a value can select the type of a field
  (`structure Entry (b : Bool) where item : Pick b`). If the type has such
  a parameter, `fields` are the representations of the fields of its
  constructors for the parameters of this application. For a type with
  indices, `args` has every argument that is not a proof, as a `term`. -/
  | data (type : Name) (args fields : Array Rep)
  /-- A type whose representation is not known where it is written: an
  application of a type variable, of a function that computes a type and
  that Lean cannot reduce, or of a component of a record of types. `args`
  are its arguments that are not proofs, each as a `term`. -/
  | unknown (head : Expr) (args : Array Rep)
  /-- An argument that is compared as a whole. Two of them are the same
  only if they are identical. -/
  | term (value : Expr)
  deriving Inhabited

/-- Replaces a variable in the terms of a representation. -/
partial def Rep.replace (x by_ : Expr) : Rep → Rep
  | .erased => .erased
  | .opaque head args => .opaque head (args.map (·.replace x by_))
  | .fn dom cod => .fn (dom.replace x by_) (cod.replace x by_)
  | .data type args fields =>
    .data type (args.map (·.replace x by_)) (fields.map (·.replace x by_))
  | .unknown head args =>
    .unknown (head.replaceFVar x by_) (args.map (·.replace x by_))
  | .term value => .term (value.replaceFVar x by_)

/-- Whether the result of a function type, or the type itself, is not
known where it is written. -/
partial def Rep.resultNotKnown : Rep → Bool
  | .unknown .. | .term _ => true
  | .fn _ cod => cod.resultNotKnown
  | _ => false

/-- The result of the comparison of the representations of two types. The
result is `unknown` if the two types cannot be compared. -/
inductive Verdict where
  | same | unknown | differ
  deriving BEq, Inhabited

/-- The verdict for a pair of types, from the verdicts for their parts. -/
def Verdict.and : Verdict → Verdict → Verdict
  | .differ, _ | _, .differ => .differ
  | .unknown, _ | _, .unknown => .unknown
  | .same, .same => .same

/-- Compares two representations. An opaque type has the representation of
every other type, because Lean code neither builds nor inspects its values
without a cast. Two applications of one opaque type, of one variable or of
one function that computes a type are the same if their arguments are
identical, and cannot be compared otherwise: such a type can depend on an
argument by more than the representation of the argument, and can be the
same for two arguments. -/
partial def Rep.compare : Rep → Rep → Verdict
  | .opaque f as, .opaque g bs =>
    if f != g || identical as bs then .same else .unknown
  | .opaque .., _ | _, .opaque .. => .same
  | .erased, .erased => .same
  | .fn d c, .fn d' c' => (d.compare d').and (c.compare c')
  | .data n as fs, .data m bs gs =>
    if n != m || as.size != bs.size then .differ
    -- Two lists of fields of different lengths end at different types.
    else if fs.size != gs.size then .unknown
    else (compareArgs as bs).and (compareArgs fs gs)
  | .unknown f as, .unknown g bs =>
    if f == g && identical as bs then .same else .unknown
  | .term a, .term b => if a == b then .same else .unknown
  -- A function type is erased if its result is, and a result that is not
  -- known can be an erased type.
  | .fn _ c, .erased | .erased, .fn _ c =>
    if c.resultNotKnown then .unknown else .differ
  | .unknown .., _ | _, .unknown .. | .term _, _ | _, .term _ => .unknown
  | _, _ => .differ
where
  compareArgs (as bs : Array Rep) : Verdict :=
    (as.zip bs).foldl (fun v (a, b) => v.and (a.compare b)) .same
  identical (as bs : Array Rep) : Bool :=
    as.size == bs.size && compareArgs as bs == .same

/-- The weak head normal form of a type, as Lean's compiler computes it
(`toLCNFType`): every definition is unfolded, including an irreducible
one. -/
partial def whnfEta (type : Expr) : MetaM Expr := do
  let type ← withTransparency .all (whnf type)
  let type' := type.eta
  if type' != type then whnfEta type' else return type

/-- Whether Lean's compiler keeps no part of a value of the type: the type
is a proposition, a type of types, a type of functions to such a type, or a
structure of which every field has such a type (as `NonemptyType`). -/
partial def isErasedType (type : Expr) : MetaM Bool := do
  if ← isProp type then return true
  match ← whnfEta type with
  | .sort _ => return true
  | .forallE n d b bi =>
    withLocalDecl n bi d fun x => isErasedType (b.instantiate1 x)
  | type =>
    let .const n us := type.getAppFn | return false
    let some (.inductInfo ind) := (← getEnv).find? n | return false
    let [ctorName] := ind.ctors | return false
    if ind.isRec || ind.numIndices > 0 then return false
    let ctor ← getConstInfoCtor ctorName
    let fields ← instantiateForall (ctor.instantiateTypeLevelParams us)
      type.getAppArgs
    forallTelescope fields fun xs _ =>
      xs.allM fun x => do isErasedType (← inferType x)

/-- The name and the arguments of the opaque type that a type in weak head
normal form is, if no Lean code can build or inspect a value of the type
without a cast. The type is declared with `opaque` or `axiom`, or is a
component of such a constant (as `Dynamic`, which is a component of
`DynamicPointed`), or is one of the two types that Lean declares as
placeholders for any boxed value. The constant must have no part that is
compiled (see `isErasedType`): the body of an opaque constant that is a
record of a type and of a value of that type builds the value without a
cast. The name of a component is the name of the constant followed by the
structure and the index of each projection. The arguments are those of the
constant, then those of each projection. -/
partial def opaque? (type : Expr) : MetaM (Option (Name × Array Expr)) := do
  match type.getAppFn with
  | .proj record index value =>
    let some (name, args) ← opaque? value | return none
    return some ((name ++ record).num index, args ++ type.getAppArgs)
  | .const n _ =>
    if n == ``NonScalar || n == ``PNonScalar then return some (n, #[])
    match (← getEnv).find? n with
    | some info@(.opaqueInfo _) | some info@(.axiomInfo _) =>
      if ← isErasedType info.type then return some (n, type.getAppArgs)
      else return none
    | _ => return none
  | _ => return none

/-- The type `T`, if `n` is the type `T._impl` by which Lean implements a
type `T` that has computed fields (see CastExceptions.lean). -/
def implemented (n : Name) : CoreM Name := do
  let .str t "_impl" := n | return n
  return if ← hasComputedFields t then t else n

/-- Whether an argument of a type is a value. A proof, a type and a
function to types are not.

The type of the argument is not reduced if it is a proposition or belongs
to `Type`. Lean's compiler does not reduce the statement of a proof, and an
argument whose type belongs to `Type` is a value, a proposition or a
predicate, whatever its type reduces to. A proposition and a predicate are
values here: a type can depend on them. -/
def isValueArg (arg : Expr) : MetaM Bool := do
  let type ← inferType arg
  if ← isProp type then return false
  if let .sort u ← inferType type then
    if u.isEquiv Level.one then return true
  if ← Compiler.LCNF.isPropFormerType type then return true
  return !(← isTypeFormerType type)

/-- Whether an argument of a type is a proof. -/
def isProofArg (arg : Expr) : MetaM Bool := do
  isProp (← inferType arg)

/-- How the constructors of an inductive type without indices use one of
its type parameters. -/
inductive Use where
  /-- No field mentions the parameter. -/
  | unused
  /-- The fields only store values of the parameter, or only proofs
  mention it. -/
  | stored
  /-- A field passes the parameter to a head under which two arguments are
  compared as a whole. -/
  | computed
  deriving BEq, Inhabited

/-- The use of a parameter by two fields. -/
def Use.join : Use → Use → Use
  | .computed, _ | _, .computed => .computed
  | .stored, _ | _, .stored => .stored
  | .unused, .unused => .unused

/-- The answers of `useOfParameter`. -/
structure Uses where
  /-- The answers, by inductive type and by position of the parameter. -/
  known : Std.HashMap (Name × Nat) Use := {}
  /-- The parameters that are being examined. -/
  examining : List (Name × Nat) := []
  /-- Whether the answer for a parameter that is being examined was
  assumed. -/
  assumed : Bool := false

abbrev Parametric := IO.Ref Uses

mutual

/-- How the constructors of an inductive type without indices use the type
parameter at `position`. If they only store values of it, the
representation of the type depends on the argument for that parameter
through the representation of the argument alone. `List α` and
`Option (α × Nat)` only store values of `α`. A structure with a field of
type `f α`, for a parameter or a function `f` that computes a type, does
not: `f` can give two types for two arguments that have one
representation. The parameter can also be a family of types
(`β : α → Type`), of which the constructors then only store values of the
types `β a`.

A parameter that only proofs mention is treated as one that is stored:
Lean declares in this way the references and the promises of the runtime
(`ST.Ref σ α` has a pointer of an opaque type and a proof of `Nonempty α`),
which hold a value of the parameter. -/
partial def useOfParameter (cache : Parametric) (ind : InductiveVal)
    (position : Nat) : MetaM Use := do
  let key := (ind.name, position)
  let uses ← cache.get
  -- A parameter that is being examined is assumed not to be used, for a
  -- type that refers to itself.
  if uses.examining.contains key then
    cache.set { uses with assumed := true }
    return .unused
  if let some use := uses.known[key]? then return use
  cache.set { uses with examining := key :: uses.examining, assumed := false }
  let mut use := Use.unused
  for ctorName in ind.ctors do
    let ctor ← getConstInfoCtor ctorName
    let fields ← forallTelescope ctor.type fun xs _ => do
      let x := xs[position]!
      let mut use := Use.unused
      for field in xs[ind.numParams...*] do
        let type ← inferType field
        if !(← isProp type) then use := use.join (← useIn cache x type)
        else if type.containsFVar x.fvarId! then use := use.join .stored
      return use
    use := use.join fields
  cache.modify fun inner =>
    -- The answers that were given under an assumption that was wrong are
    -- forgotten.
    let known :=
      if inner.assumed && use != .unused then
        inner.known.filter fun _ use => use == .computed
      else inner.known
    { known := known.insert key use, examining := uses.examining,
      assumed := uses.assumed || inner.assumed }
  return use

/-- How a type uses the variable `x`, which is a type or a family of
types. The type stores values of `x` if it mentions `x` only as the type
of a value: `x` itself or an application of `x`, a function type between
such types, or an application of an inductive type to such a type, or to a
family of such types, at a parameter that is itself stored. -/
partial def useIn (cache : Parametric) (x type : Expr) : MetaM Use := do
  if !type.containsFVar x.fvarId! then return .unused
  let type ← whnfEta type
  if !type.containsFVar x.fvarId! then return .unused
  let args := type.getAppArgs
  if type.getAppFn == x then
    return if args.any (·.containsFVar x.fvarId!) then .computed else .stored
  if let .forallE n d b bi := type then
    let dom ← useIn cache x d
    let cod ← withLocalDecl n bi d fun y => useIn cache x (b.instantiate1 y)
    return dom.join cod
  let .const n _ := type.getAppFn | return .computed
  if n == ``Quot && args.size == 2 then return ← useIn cache x args[0]!
  if (← opaque? type).isSome then return .computed
  let some (.inductInfo ind) := (← getEnv).find? n | return .computed
  if ind.numIndices > 0 then return .computed
  let mut use := Use.unused
  for arg in args, position in [0:args.size] do
    if !arg.containsFVar x.fvarId! || (← isProofArg arg) then continue
    if ← isValueArg arg then return .computed
    match ← useOfParameter cache ind position with
    | .unused => continue
    | .computed => return .computed
    | .stored =>
      -- The argument is a type, or a family of types.
      let inner ← lambdaTelescope (← whnfEta arg) fun _ body =>
        useIn cache x body
      use := use.join inner
  return use

end

/-- The arguments of a type that are not proofs, each compared as a
whole. -/
def terms (args : Array Expr) : MetaM (Array Rep) :=
  args.filterMapM fun arg => do
    return if ← isProofArg arg then none else some (.term arg)

/-- The representation of a type. A structure that Lean's compiler
represents as its only field (`hasTrivialStructure?`) has the representation
of that field, unless only a proof mentions one of its type parameters. -/
partial def repOf (cache : Parametric) (type : Expr)
    (visiting : List Expr := []) (depth : Nat := 0) : MetaM Rep := do
  if ← isProp type then return .erased
  let type ← whnfEta type
  let env ← getEnv
  if let some (n, args) ← opaque? type then
    return .opaque n (← terms args)
  match type with
  | .sort _ => return .erased
  | .forallE n d b bi =>
    let dom ← repOf cache d visiting depth
    withLocalDecl n bi d fun x => do
      match ← repOf cache (b.instantiate1 x) visiting (depth + 1) with
      | .erased => return .erased
      -- The bound variable is named after the number of enclosing function
      -- types, so that two equal dependent function types are the same.
      | cod => return .fn dom (cod.replace x (mkConst (.num `_bound depth)))
  | _ =>
    let head := type.getAppFn
    let args := type.getAppArgs
    let .const n us := head | return .unknown head (← terms args)
    -- A quotient is represented as a value of the type that it divides.
    if n == ``Quot && args.size == 2 then
      return ← repOf cache args[0]! visiting depth
    let some (.inductInfo _) := env.find? n
      | return .unknown head (← terms args)
    -- The representation of an inductive type that is not replaced by a
    -- field.
    let asInductive : MetaM Rep := do
      -- The constructors are those of `T` for a type `T._impl`.
      let n ← implemented n
      let some (.inductInfo ind) := env.find? n
        | return .unknown head (← terms args)
      -- The type of a constructor of a type with indices can compute with
      -- any argument.
      if ind.numIndices > 0 then return .data n (← terms args) #[]
      let mut reps := #[]
      for arg in args, position in [0:args.size] do
        if (← isProofArg arg) || (← isValueArg arg) then continue
        let arg ← whnfEta arg
        let use ← useOfParameter cache ind position
        -- The type is the same for every argument of a parameter that no
        -- field mentions.
        if use == .unused then continue
        if use == .computed then reps := reps.push (.term arg)
        else if (← whnfD (← inferType arg)).isSort then
          reps := reps.push (← repOf cache arg visiting depth)
        else
          -- A family of types, of which the constructors store values:
          -- the representation of its result, for named arguments. The
          -- family is applied to variables, since it need not be written
          -- as a function (`Sigma Fin`).
          let family ← inferType arg
          reps := reps.push <| ← forallTelescopeReducing family fun ys _ => do
            if ys.isEmpty then return .term arg
            let body := (mkAppN arg ys).headBeta
            let mut result ← repOf cache body visiting (depth + ys.size)
            for y in ys, i in [0:ys.size] do
              result := result.replace y (mkConst (.num `_bound (depth + i)))
            return result
      let fields ←
        if ← args.anyM isValueArg then fieldReps ind us args else pure #[]
      return .data n reps fields
    let some info ← Compiler.LCNF.hasTrivialStructure? n | asInductive
    -- A structure with a type parameter that only a proof mentions is
    -- not replaced by its field: `ST.Ref σ α` contains a pointer of an
    -- opaque type, and its accessors read an `α`.
    let ctor ← getConstInfoCtor info.ctorName
    let type := binderType ctor.type (info.numParams + info.fieldIdx)
    let some (.inductInfo ind) := env.find? n | asInductive
    for position in [0:info.numParams] do
      let mentioned :=
        type.hasLooseBVar (info.fieldIdx + info.numParams - 1 - position)
      if mentioned || (← isProofArg args[position]!)
          || (← isValueArg args[position]!) then
        continue
      if (← useOfParameter cache ind position) != .unused then
        return ← asInductive
    let fields ← instantiateForall (ctor.instantiateTypeLevelParams us)
      args[*...info.numParams]
    forallBoundedTelescope fields (some (info.fieldIdx + 1)) fun xs _ => do
      repOf cache (← inferType xs[info.fieldIdx]!) visiting depth
where
  /-- The type of the binder at a position of a constructor's type. -/
  binderType (type : Expr) (position : Nat) : Expr :=
    match type, position with
    | .forallE _ d _ _, 0 => d
    | .forallE _ _ b _, position + 1 => binderType b position
    | _, _ => type
  /-- The representations of the fields of the constructors of an inductive
  type that are values, for given parameters. Under a type that is being
  examined, the same type with the same parameters has no fields of its
  own, and with other parameters it cannot be compared. -/
  fieldReps (ind : InductiveVal) (us : List Level) (params : Array Expr) :
      MetaM (Array Rep) := do
    let applied := mkAppN (.const ind.name us) params
    if visiting.contains applied then return #[]
    if visiting.any (·.getAppFn.isConstOf ind.name) then
      return #[.term applied]
    let mut reps := #[]
    for ctorName in ind.ctors do
      let ctor ← getConstInfoCtor ctorName
      let type ← instantiateForall (ctor.instantiateTypeLevelParams us) params
      reps := reps ++ (← forallBoundedTelescope type (some ctor.numFields)
        fun xs _ => do
          let fields ← xs.filterMapM fun x => do
            if ← isValueArg x then
              let type ← inferType x
              return some (← repOf cache type (applied :: visiting) depth)
            else return none
          -- A field on which the type of a later field depends is named
          -- after its position.
          return fields.map fun field => Id.run do
            let mut field := field
            for x in xs, i in [0:xs.size] do
              let name := ((`_field).num visiting.length).num i
              field := field.replace x (mkConst name)
            return field)
    return reps

/-- A function that returns one of its arguments at another type, and that
Lean's compiler erases. `value` is the position of that argument, and
`arity` is the number of arguments after which the result has the new
type. `byProof` indicates that the function takes a proof that the two
types are equal. -/
structure CastFn where
  value : Nat
  arity : Nat
  byProof : Bool

/-- The functions whose applications are checked. Lean does not check the
first. The others take a proof that the two types are equal, which Lean's
compiler erases, so a proof by `sorry` or by an axiom is enough to compile
the program. The term `h ▸ e` and the tactics that rewrite a type are
elaborated to these functions. The table has every definition of Lean's
core that only applies `Eq.rec` or `HEq.rec` to one of its parameters.
`castFnOf` recognises the other definitions of that form. -/
def castFns : List (Name × CastFn) :=
  [(``unsafeCast, ⟨2, 3, false⟩),
   (``cast, ⟨3, 4, true⟩), (``Eq.mp, ⟨3, 4, true⟩), (``Eq.mpr, ⟨3, 4, true⟩),
   (``Eq.rec, ⟨3, 6, true⟩), (``Eq.ndrec, ⟨3, 6, true⟩),
   (``Eq.recOn, ⟨5, 6, true⟩), (``Eq.casesOn, ⟨5, 6, true⟩),
   (``Eq.ndrecOn, ⟨5, 6, true⟩), (``Eq.ndrec_symm, ⟨3, 6, true⟩),
   (``HEq.rec, ⟨3, 7, true⟩), (``HEq.ndrec, ⟨3, 7, true⟩),
   (``HEq.recOn, ⟨6, 7, true⟩), (``HEq.casesOn, ⟨6, 7, true⟩),
   (``HEq.ndrecOn, ⟨6, 7, true⟩), (``HEq.elim, ⟨5, 6, true⟩),
   (``HEq.homo_ndrec, ⟨3, 6, true⟩), (``HEq.homo_ndrec_symm, ⟨3, 6, true⟩)]

/-- The description of the constant `n` as a cast, if it is one: an entry of
`castFns`, or a definition whose body only applies a cast to one of the
parameters of the definition, as in

    def coerce {α β : Type} (h : α = β) (a : α) : β := h ▸ a

or applies a cast without its last arguments, as in

    def coerce {α β : Type} (h : α = β) : α → β := cast h

A declaration that Lean's compiler replaces by such a constant
(`@[implemented_by]`, `@[csimp]`) is a cast too, with the same description,
since the two have the same type. An application of such a declaration is
then checked as an application of the cast. `visited` has the declarations
that are being examined. -/
partial def castFnOf (env : Environment) (n : Name)
    (visited : List Name := []) : Option CastFn :=
  match castFns.lookup n with
  | some fn => some fn
  | none => do
    if visited.contains n then failure
    let visited := n :: visited
    let replaced := (Compiler.getImplementedBy? env n).bind
        (castFnOf env · visited)
      <|> ((Compiler.CSimp.ext.getState env).map.find? n).bind
        (castFnOf env ·.toDeclName visited)
    if let some fn := replaced then return fn
    let info ← env.find? n
    -- The value of a theorem is a proof.
    if info matches .thmInfo _ then failure
    let (params, body) := body 0 (← info.value? (allowOpaque := true))
    let .const f _ := body.getAppFn | failure
    let fn ← castFnOf env f visited
    let args := body.getAppArgs
    if args.size > fn.arity then failure
    -- The body can lack the last arguments of the cast, which are then
    -- the arguments of the definition after its parameters.
    let arity := params + (fn.arity - args.size)
    if h : fn.value < args.size then
      let .bvar i := args[fn.value] | failure
      if i >= params then failure
      return { fn with value := params - 1 - i, arity }
    else return { fn with value := params + (fn.value - args.size), arity }
where
  /-- The number of parameters of a function, and its body. -/
  body (params : Nat) : Expr → Nat × Expr
    | .lam _ _ b _ => body (params + 1) b
    | .mdata _ e => body params e
    | e => (params, e)

/-- The description as a cast of a term that is a constant. -/
def castFn? (env : Environment) (e : Expr) : Option (Name × CastFn) :=
  match e with
  | .const n _ => (castFnOf env n).map (n, ·)
  | _ => none

/-- A term in which each variable of a `let` or of a `have` is replaced by
its value, repeatedly. -/
partial def withLetValues (e : Expr) : MetaM Expr := do
  for fvarId in (collectFVars {} e).fvarIds do
    if let some value := (← fvarId.getDecl).value? (allowNondep := true) then
      return ← withLetValues (e.replaceFVar (.fvar fvarId) value)
  return e

/-- The option of `ocamlopt` that accepts the casts that the check
rejects, and the argument by which the driver passes it to the exporter. -/
def allowCastsOption : String := "-lean-allow-unsafe-casts"
def allowCastsArg : String := "--allow-unsafe-casts"

/-- The term `e` without the annotations of its head, and with a `let` that
is the head of an application moved outside the application:
`(let x := v; b) a` becomes `let x := v; b a`. The arguments must have no
loose bound variable. -/
partial def exposeHead (e : Expr) : Expr :=
  match e.getAppFn with
  | .mdata _ f => exposeHead (mkAppN f e.getAppArgs)
  | .letE n type value body nondep =>
    if e.isApp then .letE n type value (mkAppN body e.getAppArgs) nondep
    else e
  | _ => e

/-- Whether a term is a local function: a `fun`, also under an annotation,
under a `let` or applied to some of its arguments, or the name that a
`let` gives to such a function. -/
partial def isLocalFn (e : Expr) : Bool :=
  match (exposeHead e).headBeta with
  | .lam .. => true
  | .letE _ _ value body _ =>
    isLocalFn (if isLocalFn value then body.instantiate1 value else body)
  | _ => false

/-- The term `e`, in which a variable of a `let` at the head is replaced by
its value, repeatedly. -/
partial def withHeadValue (e : Expr) : MetaM Expr := do
  let e := exposeHead e
  let .fvar x := e.getAppFn | return e
  let some value := (← x.getDecl).value? (allowNondep := true) | return e
  withHeadValue (mkAppN value e.getAppArgs)

/-- The annotation of a copy of a local function that `forEachCast` writes
in place of the name of the function. -/
def copyKey : Name := `lcnfExport.copyOfLocalFunction

/-- A copy of a local function, with its annotation. -/
def markCopy (e : Expr) : Expr :=
  .mdata (MData.empty.setBool copyKey true) e

/-- The number of annotations of a copy at the head of a term. -/
partial def copiesAtHead (e : Expr) : Nat :=
  match e.getAppFn with
  | .mdata data f => copiesAtHead f + if data.contains copyKey then 1 else 0
  | _ => 0

/-- The number of copies of local functions that `forEachCast` visits in
one declaration, at most. A function that applies another one twice
doubles the number of copies, so a declaration can need any number of
them. A declaration that needs more is an error. -/
def maxCastCopies : Nat := 10000

/-- The state of `forEachCast`. -/
structure CastVisit where
  /-- The applications that were visited. -/
  seen : Std.HashSet Expr := {}
  /-- The number of copies of local functions that were visited. -/
  copies : Nat := 0
  /-- The variables of the arguments, other than the value, of the casts
  that were accepted because of their proof. -/
  trusted : FVarIdSet := {}

/-- Calls `k` for each application of a cast (see `castFnOf`) in the term
`e`, with the name and the description of the function, its arguments, the
type of the value and its type after the cast. An application with fewer
arguments than `arity` is examined as if it were applied to variables.
Types are not visited, because they are erased. `k` returns whether it
accepts the cast only because of the proof.

A local function that is applied is replaced by its body, so that a proof
that it takes as an argument is seen where it is used. The function is
applied where it is written in front of its arguments, also under an
annotation or under a `let`, or where a `let` or a `have` names it and the
name is applied. A function that a `let` names is first visited with its
parameters as variables, as any other local function. It is then copied to
each place where its name is written only if that can change an answer of
`k`: a cast in the function was accepted because of its proof, and an
argument of that cast other than the value mentions a parameter of the
function. A function that a `let` names and that is not copied is still
replaced by its body where it is applied to a local function with a cast.
A cast without all its arguments that a `let` names is written in place
of its name where the name is applied. The parameter of any other local
function is a hypothesis. -/
partial def forEachCast (e : Expr)
    (k : Name → CastFn → Array Expr → Expr → Expr → MetaM Bool) :
    MetaM Unit := do
  let env ← getEnv
  -- The replacements below add no constant to the term.
  let casts : NameSet := e.getUsedConstants.foldl (init := {}) fun casts n =>
    if (castFnOf env n).isSome then casts.insert n else casts
  if casts.isEmpty then return
  let hasCast (e : Expr) : Bool :=
    (e.find? fun c => c.isConst && casts.contains c.constName!).isSome
  let rec visit (e : Expr) : StateRefT CastVisit MetaM Unit := do
    let copies := copiesAtHead e
    if copies > 0 then
      modify fun state => { state with copies := state.copies + copies }
      if (← get).copies > maxCastCopies then
        throwError "the check of casts stops after {maxCastCopies} copies \
          of the local functions of this declaration: it copies a local \
          function that takes the proof of a cast to each place where the \
          function is applied. Write these local functions as definitions, \
          or pass {allowCastsOption} to ocamlopt, which does not check the \
          casts."
    match exposeHead e with
    | e@(.app ..) | e@(.const ..) =>
      -- A term that elaboration shares is visited once.
      if (← get).seen.contains e then return
      modify fun state => { state with seen := state.seen.insert e }
      let f := e.getAppFn
      if f.isLambda then return ← visit e.headBeta
      let args := e.getAppArgs
      -- The name of a cast without all its arguments, or of a local
      -- function that was not copied.
      if f.isFVar then
        let value ← withHeadValue f
        if (castFn? env value.getAppFn).isSome || (isLocalFn value
            && args.any fun arg => isLocalFn arg && hasCast arg) then
          visit (mkAppN (markCopy value) args)
      match castFn? env f with
      | some (name, fn) =>
        let applied (args : Array Expr) : StateRefT CastVisit MetaM Unit := do
          let args := args[*...fn.arity].toArray
          let byProof ← k name fn args (← inferType args[fn.value]!)
            (← inferType (mkAppN f args))
          if byProof then
            let mut vars : CollectFVars.State := {}
            for arg in args, position in [0:args.size] do
              if position != fn.value then
                vars := collectFVars vars (← withLetValues arg)
            modify fun state => { state with
              trusted := vars.fvarIds.foldl (·.insert ·) state.trusted }
        if args.size >= fn.arity then applied args
        else
          let missing := fn.arity - args.size
          forallBoundedTelescope (← inferType e) (some missing) fun xs _ => do
            if xs.size != missing then
              throwError "the check of casts cannot find the arguments of \
                an application of {.ofConstName name}"
            applied (args ++ xs)
      | none => if !f.isConst then visit f
      args.forM visit
    | e@(.lam ..) => lambdaTelescope e fun _ body => visit body
    | .letE n type value body _ =>
      let fn := (exposeHead value).headBeta
      let copied ←
        if fn.isLambda then
          lambdaTelescope fn fun xs body => do
            visit body
            let trusted := (← get).trusted
            return xs.any fun x => trusted.contains x.fvarId!
        else
          visit value
          -- A function under a `let` is copied if it has a cast.
          pure (isLocalFn value && hasCast value)
      if copied then visit (body.instantiate1 (markCopy value))
      else withLetDecl n type value fun x => visit (body.instantiate1 x)
    | .proj _ _ e => visit e
    | _ => return
  (visit e).run' {}

/-- The option of Lean's `Core.Context` that records that `allowCastsArg`
was given. -/
def allowCastsName : Name := `lcnfExport.allowUnsafeCasts

/-- Whether the compiled file of a module is a file of Lean's toolchain. A
module of the user that has the name of a module of Lean's libraries is
not. The directory of the toolchain is the last entry of the search path
(see `initSearchPath`). -/
def isToolchainModule (modName : Name) : IO Bool := do
  let some lib := (← searchPathRef.get).getLast? | return false
  let lib := (← IO.FS.realPath lib).toString
  let olean := (← IO.FS.realPath (← findOLean modName)).toString
  return olean.startsWith (lib ++ "/")

/-- The declarations that a table of CastExceptions.lean names for a
module. -/
def exceptionsIn (table : List (Name × Name)) (modName : Name) :
    IO (List Name) := do
  let decls := table.filterMap fun (m, d) =>
    if m == modName then some d else none
  if decls.isEmpty || !(← isToolchainModule modName) then return []
  return decls

/-- Whether a module is not compiled, because a declaration of it is in
`wrongCasts`. -/
def isNotCompiled (modName : Name) : IO Bool :=
  return !(← exceptionsIn wrongCasts modName).isEmpty

/-- Whether a declaration belongs to a module that is not compiled. -/
def inModuleNotCompiled (n : Name) : CoreM Bool := do
  let env ← getEnv
  let some idx := env.getModuleIdxFor? n | return false
  isNotCompiled env.header.moduleNames[idx]!

/-- The declarations of the modules that are not compiled, other than
`modName`. -/
def declsNotCompiled (modName : Name) : CoreM NameSet := do
  let env ← getEnv
  let mut decls : NameSet := {}
  for m in (wrongCasts.map (·.1)).eraseDups do
    if m == modName then continue
    let some idx := env.getModuleIdx? m | continue
    if ← isNotCompiled m then
      decls := env.header.moduleData[idx.toNat]!.constNames.foldl
        (·.insert ·) decls
  return decls

/-- The reason for which the declaration `n` is rejected, if it refers to a
declaration of `notCompiled`, in its type, in its value or as its
implementation. Lean's compiler can copy the code of that declaration, with
its cast, into the code of `n`. -/
def referenceNotCompiled? (notCompiled : NameSet) (n : Name) :
    CoreM (Option MessageData) := do
  let env ← getEnv
  let some info := env.find? n | return none
  let refersTo? (e : Expr) : Option Name :=
    (e.find? fun c => c.isConst && notCompiled.contains c.constName!).map
      (·.constName!)
  let implementation? :=
    (Compiler.getImplementedBy? env n).filter notCompiled.contains
  -- The value of a theorem is a proof, which is erased.
  let value? :=
    if info matches .thmInfo _ then none
    else info.value? (allowOpaque := true)
  let some c :=
      implementation? <|> refersTo? info.type <|> value?.bind refersTo?
    | return none
  return some m!"the declaration refers to {.ofConstName c}. OxCaml does \
    not compile the module of Lean's libraries that declares it, because \
    the code of that module casts values between types that OxCaml does \
    not represent in the same way."

/-- The axioms on which a proof can depend and still show what it
states. A proof by `native_decide` declares an axiom of its own, which
cannot be told from an axiom of the program, and is not one of them. -/
def standardAxioms : List Name :=
  [``propext, ``Quot.sound, ``Classical.choice]

/-- For the constants examined so far, whether each depends on `sorry` or
on an axiom that is not standard. -/
abbrev Axioms := IO.Ref (Std.HashMap Name Bool)

/-- Whether a constant of this type is a type, a function to types or a
predicate. -/
def isTypeFormer : Expr → Bool
  | .forallE _ _ body _ => isTypeFormer body
  | .mdata _ type => isTypeFormer type
  | .sort _ => true
  | _ => false

mutual

/-- Whether a term depends on `sorry`, on an axiom that is not one of
`standardAxioms` or on an `unsafe` constant, directly or through the
constants to which it refers. Lean's kernel does not check that an unsafe
definition ends or that an unsafe inductive type is positive, so a proof
that uses one shows nothing. A constant that is a type, a function to
types or a predicate is otherwise not examined: it gives no proof, even if
its declaration depends on an axiom. The noConfusion function that Lean
generates for an inductive type rewrites along a proof that names the
type. -/
partial def usesOtherAxiom (cache : Axioms) (env : Environment) (e : Expr) :
    IO Bool :=
  e.getUsedConstants.anyM (constUsesOtherAxiom cache env)

partial def constUsesOtherAxiom (cache : Axioms) (env : Environment)
    (n : Name) : IO Bool := do
  if let some answer := (← cache.get)[n]? then return answer
  -- A constant does not depend on an axiom through itself.
  cache.modify (·.insert n false)
  let answer ← match env.find? n with
    | none => pure false
    | some info =>
      if info.isUnsafe then pure true
      else if isTypeFormer info.type then pure false
      else if info matches .axiomInfo _ then
        pure !(standardAxioms.contains n)
      else
        usesOtherAxiom cache env info.type
          <||> (match info.value? (allowOpaque := true) with
            | some value => usesOtherAxiom cache env value
            | none => pure false)
  cache.modify (·.insert n answer)
  return answer

end

/-- Whether Lean finds within a limit that two types are equal by
definition. The two then are one type. -/
def sameType (src dst : Expr) : MetaM Bool :=
  tryCatchRuntimeEx
    (withNewMCtxDepth <| withCurrHeartbeats <|
      withTheReader Core.Context
        (fun context => { context with maxHeartbeats := 20000 * 1000 })
        (isDefEq src dst))
    fun _ => return false

/-- The reason for which the check rejects the declaration `n`, if there
is one. The declaration applies a cast to two types whose representations
differ, or to two types that cannot be compared and that are not equal by
definition. In the second case, a cast by a proof is only rejected if the
proof depends on `sorry`, on an axiom that is not standard or on an unsafe
declaration: a proof that does not shows that the two types are equal. A
hypothesis is trusted: a variable of the proof that a function, a match or
the declaration binds is supplied elsewhere, and is not examined here. -/
def rejectedCast? (parametric : Parametric) (axioms : Axioms) (n : Name) :
    MetaM (Option MessageData) := do
  let env ← getEnv
  let some info := env.find? n | return none
  -- A proof is erased.
  if info matches .thmInfo _ then return none
  if ← isProp info.type then return none
  -- The functions of `castFns` are examined where they are applied.
  if (castFns.lookup n).isSome then return none
  let some value := info.value? (allowOpaque := true) | return none
  let rejected ← IO.mkRef none
  forEachCast value fun name fn args src dst => do
    if (← rejected.get).isSome || src == dst then return false
    -- Each type is printed on one line.
    let printed (type : Expr) : MetaM String :=
      return (← ppExpr type).pretty (width := 100000)
    -- A type that Lean cannot reduce within its limits cannot be compared.
    let verdict ← tryCatchRuntimeEx
      (do return (← repOf parametric src).compare (← repOf parametric dst))
      fun e => do
        throwError "the check of casts cannot compare the types \
          {← printed src} and {← printed dst} of an application of \
          {.ofConstName name}: {e.toMessageData}"
    if verdict == .same then return false
    if verdict == .unknown then
      if ← sameType src dst then return false
    -- A function of `castFns` takes the proof as an argument. A
    -- definition that only casts can make the proof from any of its
    -- arguments other than the value and the types.
    let primitive := (castFns.lookup name).isSome
    let proved ← (pure fn.byProof)
      <&&> notM (constUsesOtherAxiom axioms env name)
      <&&> notM ((args.zipIdx.filter (·.2 != fn.value)).anyM fun arg => do
        let type ← inferType arg.1
        if primitive then
          if !(← isProp type) then return false
        else if ← isTypeFormerType type then return false
        -- A variable of a `let` stands for its value.
        usesOtherAxiom axioms env (← withLetValues arg.1))
    if verdict == .unknown then
      -- The cast is accepted because of its proof, which can be a
      -- hypothesis.
      if proved then return true
      if ← isComputedFieldsCast n src dst then return false
    let reason :=
      if verdict == .differ then
        "OxCaml does not represent these two types in the same way, so \
        the value would be read wrongly."
      else
        "OxCaml cannot check that it represents these two types in the \
        same way: a part of one of them is a type variable, is computed \
        from a value that is not known, or cannot be compared with the \
        other type."
    let proof :=
      if !fn.byProof then ""
      else if proved then
        " The proof that the two types are equal depends neither on \
        `sorry`, nor on an axiom other than Lean's standard axioms, nor on \
        an unsafe declaration. Either this code cannot be reached, or the \
        check of casts is wrong about these two types, which is a defect \
        to report."
      else
        " The proof that the two types are equal depends on `sorry`, on \
        an axiom other than Lean's standard axioms or on an unsafe \
        declaration, so it does not show that they are."
    rejected.set <| some m!"{.ofConstName name} changes the type of a \
      value from {← printed src} to {← printed dst}. {reason}{proof} \
      Remove the cast, or pass {allowCastsOption} to ocamlopt, which \
      accepts such casts: the behaviour of the program is then undefined \
      where it reads the value."
    return false
  rejected.get

/-- Checks the casts of every declaration of a module (see `rejectedCast?`
and CastExceptions.lean), unless `allowCastsArg` was given. A reference to
a declaration that is not compiled is rejected in both cases. Returns
whether the module itself is not compiled. -/
def checkModuleCasts (modName : Name) (modIdx : ModuleIdx) : CoreM Bool := do
  let wrong ← exceptionsIn wrongCasts modName
  let some data := (← getEnv).header.moduleData[modIdx.toNat]?
    | return !wrong.isEmpty
  let allowed := (← getOptions).getBool allowCastsName
  let exceptions := wrong ++ (← exceptionsIn harmlessCasts modName)
  let notCompiled ← declsNotCompiled modName
  let parametric ← IO.mkRef {}
  let axioms ← IO.mkRef {}
  let mut unused := exceptions
  for n in data.constNames do
    if let some reason ← referenceNotCompiled? notCompiled n then
      inDecl modName n (throwError reason)
    if allowed then continue
    -- A failure of Lean while a declaration is examined is an error that
    -- names the declaration.
    let rejected? ← inDecl modName n <|
      tryCatchRuntimeEx (rejectedCast? parametric axioms n).run' fun e =>
        if e.isRuntime then
          throwError "the check of casts failed: {e.toMessageData}"
        else throw e
    let some reason := rejected? | continue
    match exceptions.find? (·.isPrefixOf (privateToUserName n)) with
    | some d => unused := unused.erase d
    | none =>
      let ofLean ← try isToolchainModule modName catch _ => pure false
      let tables := if ofLean then " The module belongs to Lean's \
        libraries, whose accepted casts are listed in \
        LcnfExport/CastExceptions.lean." else ""
      inDecl modName n (throwError "{reason}{tables}")
  if let d :: _ := unused then
    if !allowed then
      throwError "module {modName}: the declaration {d} no longer applies \
        a cast that the check of casts rejects. Remove its entry from \
        LcnfExport/CastExceptions.lean."
  return !wrong.isEmpty

end LcnfExport
