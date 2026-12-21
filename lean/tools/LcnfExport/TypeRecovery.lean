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
The information that the lowered code no longer contains, recorded from the
mono code: the types of variables for which Lean only has `lcAny`, the types
matched on and the values that are known.

A type that the mono code has lost is recovered in one of two ways. The first
uses the mono types of the surrounding code alone. The second uses the types
of the Lean program (the types that the kernel checked), which name the
values that a type depends on. The mono code replaces every such value with
`lcAny`. The second way is used only for a declaration in which the first
leaves a constructor index without its type (see `collectDecl`).
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- Whether a recovered type is more informative than `lcAny` for the code
that relies on the types of variables. This is the case for an inductive
type, applied or not, and for a function type, whose result may be an
inductive type (see `matchType`). -/
def isKnownType (env : Environment) (type : Expr) : Bool :=
  match type.getAppFn with
  | .const typeName _ => (env.find? typeName matches some (.inductInfo _))
  | .forallE .. => true
  | _ => false

/-- Whether a type mentions `lcAny`. Lean replaces with `lcAny` any type that
mentions a type parameter that the code no longer has, so a function
`α → β` becomes `lcAny → lcAny`. -/
def hasAny (type : Expr) : Bool := (type.find? (·.isAny)).isSome

/-- Whether two mono types can be the types of one value: they are equal
wherever neither is `lcAny`. -/
partial def compatibleTypes (a b : Expr) : Bool :=
  let a := a.consumeMData
  let b := b.consumeMData
  a.isAny || b.isAny || a == b
    || match a, b with
      | .forallE _ d r _, .forallE _ d' r' _ =>
        compatibleTypes d d' && compatibleTypes r r'
      | .app .., .app .. =>
        a.getAppFn == b.getAppFn && a.getAppNumArgs == b.getAppNumArgs
          && (a.getAppArgs.zip b.getAppArgs).all fun (x, y) =>
            compatibleTypes x y
      | _, _ => false

/-- The type to give a variable whose type in the mono code is `declared`,
when the surrounding code shows it to have type `recovered`. The result is
`recovered` if it is more informative, that is if `declared` is `lcAny` and
`recovered` is known (see `isKnownType`), or if `declared` mentions `lcAny`
and `recovered` does not. Otherwise the result is `declared`, which is never
replaced by a less informative type, nor by a type that contradicts it (see
`compatibleTypes`). -/
def refine (env : Environment) (declared : Expr) : Option Expr → Expr
  | some recovered =>
    if (declared.isAny && isKnownType env recovered)
        || (hasAny declared && !hasAny recovered
          && compatibleTypes declared recovered) then recovered
    else declared
  | none => declared

/-- The type of the result of applying a function of type `type` to `n`
arguments, if `type` determines it. -/
def appliedType? (type : Expr) : Nat → Option Expr
  | 0 => some type
  | n + 1 =>
    match type with
    | .forallE _ _ body _ =>
      if body.hasLooseBVars then none else appliedType? body n
    | _ => none

/-- The number of heartbeats that one use of the types of the Lean program
may take (see `withLeanTypes`). This is the default limit of Lean's
elaborator, which checked those types. -/
def leanTypeBudget : Nat := 200000 * 1000

/-- Runs `act` where the variables of `lctx` have their Lean types. Returns
`none` if `act` fails or exhausts its budget. `act` reduces types that the
program computes, which may take arbitrarily long, and it fails on a type
that mentions a variable whose Lean type is not known. A type that is not
recovered is never a wrong type. -/
def withLeanTypes (lctx : LocalContext) (act : MetaM α) : CoreM (Option α) :=
  Core.tryCatchRuntimeEx
    (withCurrHeartbeats <|
      withReader (fun ctx => { ctx with maxHeartbeats := leanTypeBudget }) <|
        some <$> act.run' { lctx })
    fun _ => pure none

/-- The types of the first binders of the function type `type`, and the rest
of `type`, when `args` are substituted for those binders. Only the binders
that `type` shows are instantiated, so there may be fewer types than
arguments. -/
def instantiateBinders (type : Expr) (args : Array Expr) :
    Array Expr × Expr := Id.run do
  let mut type := type
  let mut domains := #[]
  for arg in args do
    let .forallE _ domain body _ := type | break
    domains := domains.push domain
    type := body.instantiate1 arg
  return (domains, type)

/-- The Lean type of the constructor `ctorName` in a value of Lean type
`type`, as a function of the fields alone: the parameters are those of
`type`. Returns `none` if `type` is not the inductive type of the constructor
applied to its parameters. -/
def ctorTypeAt? (env : Environment) (ctorName : Name) (type : Expr) :
    Option Expr := do
  let some (.ctorInfo info) := env.find? ctorName | none
  let .const typeName us := type.getAppFn | none
  let args := type.getAppArgs
  guard (typeName == info.induct && us.length == info.levelParams.length)
  let ctorType := info.type.instantiateLevelParams info.levelParams us
  let (params, fields) :=
    instantiateBinders ctorType (args.extract 0 info.numParams)
  guard (params.size == info.numParams)
  return fields

/-- The Lean type of the values that represent, in the compiled code, the
values of Lean type `type`. Lean compiles a structure to its field if its
constructor has one field that is not a type or a proof, so the result is the
type of that field for such a structure. Otherwise the result is `type` in
weak head normal form. As in Lean's compiler (`toLCNFType`), the reduction
unfolds every definition. Fails for `NonScalar` and `PNonScalar`: nothing is
known of a value of these types, although Lean compiles them to a natural
number. -/
partial def representedType (type : Expr) : MetaM Expr := do
  let type ← Meta.withTransparency .all (Meta.whnf type)
  let .const typeName _ := type.getAppFn | return type
  -- Lean's library stores a value of any type as a `NonScalar`, by a cast.
  if typeName == ``NonScalar || typeName == ``PNonScalar then
    throwError "a value of type {typeName} is a value of another type"
  let some info ← hasTrivialStructure? typeName | return type
  let some fields := ctorTypeAt? (← getEnv) info.ctorName type | return type
  let some field := (getParamTypes fields)[info.fieldIdx]? | return type
  -- The type of the field depends on an earlier field, which is a type or a
  -- proof.
  if field.hasLooseBVars then return type
  representedType field

/-- The type, in the mono code, of a value of Lean type `type`: the type that
represents `type` (see `representedType`), converted by Lean's own
conversions to the types of the compiled code. -/
def monoOfLean? (lctx : LocalContext) (type : Expr) : CoreM (Option Expr) :=
  withLeanTypes lctx do
    toMonoType (← toLCNFType (← representedType type))

/-- The types of the variables in scope. -/
structure Types where
  /-- The type of each variable in the mono code, or a more informative type
  recovered for it (see `refine`). -/
  mono : Std.HashMap FVarId Expr := {}
  /-- The variables whose types in the Lean program are known, with those
  types, or `none` if these types are not consulted. Such a type may mention
  other variables. A variable whose Lean type is a structure that Lean
  compiles to its field is that field (see `representedType`). -/
  lean : Option LocalContext := none

/-- `types` extended with the variable `x`, whose type in the mono code is
`declared`. `leanType` is its type in the Lean program, if known, and
`recovered` the type that the mono types of the surrounding code show it to
have, if any. -/
def Types.bind (types : Types) (x : FVarId) (name : Name) (declared : Expr)
    (leanType : Option Expr) (recovered : Option Expr := none) :
    CoreM Types := do
  let env ← getEnv
  let mut type := declared
  let mut lean := types.lean
  if let (some lctx, some leanType) := (types.lean, leanType) then
    if hasAny type then
      type := refine env type (← monoOfLean? lctx leanType)
    lean := some (lctx.mkLocalDecl x name leanType)
  type := refine env type recovered
  return { mono := types.mono.insert x type, lean }

/-- `types` extended with the parameters `ps`, where the code passes
arguments of the types `args` for them. -/
def Types.bindParams (types : Types) (ps : Array (Param .pure))
    (args : ArgTypes) : CoreM Types := do
  let mut types := types
  for p in ps, i in [0:ps.size] do
    let (mono, leanType) := args[i]?.getD (none, none)
    types ← types.bind p.fvarId p.binderName p.type leanType mono
  return types

/-- The types of the arguments `args`: for each argument, its type in
`types.mono` and its type in the Lean program. If `closed` is set, the types
are used out of the scope of the variables of the arguments, so a Lean type
that mentions a variable is unknown. -/
def argTypes (types : Types) (args : Array (Arg .pure)) (closed := false) :
    ArgTypes :=
  let lctx := types.lean.getD {}
  args.map fun arg =>
    match arg with
    | .fvar x =>
      let leanType := (lctx.find? x).map (·.type)
      (types.mono[x]?, leanType.filter fun type => !(closed && type.hasFVar))
    | _ => (none, none)

/-- `earlier` with the types `here`, where the code passes arguments of the
types `here` for the same parameters. Two Lean types agree if they are
definitionally equal, or differ only in universe levels: the mono code has
none, so the levels of a type found from it are not all known (see
`leanResultType?`). The variables of the types are those of `lctx`. -/
def mergeArgTypes (lctx : LocalContext) (earlier : Option ArgTypes)
    (here : ArgTypes) : CoreM ArgTypes := do
  let withoutLevels (type : Expr) := type.replaceLevel fun _ => some .zero
  let some earlier := earlier | return here
  let mut both := #[]
  for (mono, leanType) in earlier, (mono', leanType') in here do
    let agree ←
      match leanType, leanType' with
      | some type, some type' =>
        pure (withoutLevels type == withoutLevels type')
          <||> return (← withLeanTypes lctx do
            Meta.withTransparency .all (Meta.isDefEq type type')) == some true
      | _, _ => pure false
    both := both.push
      (if mono == mono' then mono else none,
       if agree then leanType else none)
  return both

/-- `earlier` with the types of the arguments `args`, which the code passes
for the same parameters (see `argTypes` and `mergeArgTypes`). -/
def addArgTypes (types : Types) (args : Array (Arg .pure))
    (earlier : Option ArgTypes) (closed := false) : CoreM ArgTypes :=
  mergeArgTypes (types.lean.getD {}) earlier (argTypes types args closed)

/-- The type whose constructor index a mono value computes, or `lcAny` if
that type is not certain. Lean implements `T.ctorIdx` as `getObjTagNat`,
which returns the tag of the object, and inlines it. The type is that of the
argument.

Lean does not implement the constructor index of a type of the runtime in
this way. An argument has such a type in the mono code where the code has
cast the value: the function of the library that maps an array stores its
elements as values of a structure whose field is a natural number, and
passes each one to the function that it applies. The type of the argument
in the mono code is therefore not relied on. Where the types of the Lean
program are consulted, the type is that of the argument in the Lean program,
and it is `lcAny` if that type is not known or is not an inductive type.
The runtime computes the tag of a value only where the Lean program confirms
that the value has a type of the runtime. The tag that the runtime computes
for a value of another type is not the constructor index if the type has
both constant and non-constant constructors. The type is also `lcAny` if
the mono code and the Lean program give the argument two different
inductive types. -/
def ctorIdxType? (types : Types) : LetValue .pure → CoreM (Option Name)
  | .const ``getObjTagNat _ args _ => do
    let #[_, .fvar x] := args | return some ``lcAny
    let some (Expr.const typeName _) := types.mono[x]?.map (·.getAppFn)
      | return some ``lcAny
    let leanName? ←
      match types.lean.bind fun lctx => (lctx.find? x).map (lctx, ·) with
      | some (lctx, decl) =>
        pure <| (← monoOfLean? lctx decl.type).bind fun type =>
          match type.getAppFn with
          | .const leanName _ => some leanName
          | _ => none
      | none => pure none
    let isInductive (n : Name) : CoreM Bool :=
      return (← getEnv).find? n matches some (.inductInfo _)
    if !isRuntimeBuiltinType typeName then
      -- The two sources of types name different inductive types.
      if let some leanName := leanName? then
        if leanName != typeName && (← isInductive leanName) then
          return some ``lcAny
      return some typeName
    -- `collectDecl` consults the types of the Lean program for a declaration
    -- in which an argument has a type of the runtime.
    if types.lean.isNone then return some typeName
    let some leanName := leanName? | return some ``lcAny
    return some (if ← isInductive leanName then leanName else ``lcAny)
  | _ => return none

/-- The types of the fields of a constructor in a value of type `type`. These
are the types given by the type of the constructor, with the parameters of
`type` substituted for its own, and translated as in the mono code. This
matters because, in that code, a field whose type is a structure with one
field is a value of the type of that field. Returns `none` if `type` is not
the type of the constructor applied to its parameters. -/
def fieldTypes? (ctorName : Name) (type : Expr) :
    CoreM (Option (Array Expr)) := do
  let some (.ctorInfo info) := (← getEnv).find? ctorName | return none
  let args := type.getAppArgs
  if !type.getAppFn.isConstOf info.induct || args.size < info.numParams then
    return none
  let mut ctorType ← getOtherDeclBaseType ctorName []
  for i in [0:info.numParams] do
    let .forallE _ _ body _ := ctorType | return none
    ctorType := body.instantiate1 args[i]!
  let mut fields := #[]
  for _ in [0:info.numFields] do
    let .forallE _ fieldType body _ := ctorType | return none
    fields := fields.push (← toMonoType fieldType)
    -- A later field may depend on this one, whose value is not known.
    ctorType := body.instantiate1 anyExpr
  return some fields

/-- The Lean types of the fields `ps` of the constructor `ctorName` in the
value `discr`, if the Lean type of `discr` is known. The code matches on
`discr` with the constructors of the type that represents its Lean type. The
kernel gives each field of a constructor of that type the type of its binder
in the type of the constructor, with the parameters of the type and the
earlier fields substituted. -/
def leanFieldTypes? (types : Types) (discr : FVarId) (ctorName : Name)
    (ps : Array (Param .pure)) : CoreM (Option (Array Expr)) := do
  let some lctx := types.lean | return none
  let some decl := lctx.find? discr | return none
  let fields ← withLeanTypes lctx do
    let type ← representedType decl.type
    let some ctorType := ctorTypeAt? (← getEnv) ctorName type | return none
    let (fields, _) := instantiateBinders ctorType (ps.map (.fvar ·.fvarId))
    return if fields.size == ps.size then some fields else none
  return fields.join

/-- `types` extended with the fields `ps` of the alternative for a constructor
in a match on `discr`. When Lean generates the match itself, for a projection,
it replaces with `lcAny` any part of the type of a field that mentions a
parameter of the inductive type. For example, the second component of a
`Nat × Paint` becomes `lcAny`, and a field `α → β` of a structure `Env α β`
becomes `lcAny → lcAny`. Such a field is given the type that the constructor
gives it at the type of `discr`, if that type is more informative (see
`refine`). The types of the values that the code computes from the field are
then known (see `ctorIdxType?`). -/
def addFields (types : Types) (discr : FVarId) (ctorName : Name)
    (ps : Array (Param .pure)) : CoreM Types := do
  let fields ←
    match ps.any (hasAny ·.type), types.mono[discr]? with
    | true, some discrType => fieldTypes? ctorName discrType
    | _, _ => pure none
  let fields := fields.filter (·.size == ps.size)
  let leanFields ← leanFieldTypes? types discr ctorName ps
  let mut types := types
  for p in ps, i in [0:ps.size] do
    types ← types.bind p.fvarId p.binderName p.type
      (leanFields.bind (·[i]?)) (fields.bind (·[i]?))
  return types

/-- `types` in the alternative for the constructor `ctorName`, with the
fields `ps`, of a match on `discr`. The code of the alternative runs only if
the value of `discr` is that constructor, applied to the parameters of the
type of `discr` and to the fields. The Lean type of a variable in scope is a
type of its value whatever the value of `discr` is. In the alternative, the
variable therefore has that type with the application substituted for
`discr`. For example, `x : Kind b` is a `Kind true` in the alternative for
`Bool.true` of a match on `b`. The substitution holds in this alternative
only: the result is not used for the other alternatives, nor after the
match.

Nothing is substituted if the Lean type of `discr` is not the inductive type
of the constructor. The code then matches on the field of a structure that
Lean compiles to its field (see `representedType`), and the value of `discr`
is not an application of the constructor. -/
def Types.inAlt (types : Types) (discr : FVarId) (ctorName : Name)
    (ps : Array (Param .pure)) : CoreM Types := do
  let some lctx := types.lean | return types
  let some decl := lctx.find? discr | return types
  let dependents := lctx.foldl (init := #[]) fun dependents d =>
    if d.type.containsFVar discr then dependents.push d else dependents
  if dependents.isEmpty then return types
  let env ← getEnv
  let value ← withLeanTypes lctx do
    let type ← Meta.withTransparency .all (Meta.whnf decl.type)
    let some (.ctorInfo info) := env.find? ctorName | return none
    let .const typeName us := type.getAppFn | return none
    let args := type.getAppArgs
    if typeName != info.induct || us.length != info.levelParams.length
        || args.size < info.numParams || ps.size != info.numFields then
      return none
    return some (mkAppN (.const ctorName us)
      (args.extract 0 info.numParams ++ ps.map (.fvar ·.fvarId)))
  let some value := value.join | return types
  let mut lctx := lctx
  let mut mono := types.mono
  for d in dependents do
    let type := d.type.replaceFVar (.fvar discr) value
    lctx := lctx.setType d.fvarId type
    if let some declared := mono[d.fvarId]? then
      if hasAny declared then
        let recovered ← monoOfLean? lctx type
        mono := mono.insert d.fvarId (refine env declared recovered)
  return { mono, lean := some lctx }

/-- The type of field `idx` of a structure `typeName` in a value of type
`type` (see `fieldTypes?`). -/
def projType? (typeName : Name) (idx : Nat) (type : Expr) :
    CoreM (Option Expr) := do
  let some (.inductInfo info) := (← getEnv).find? typeName | return none
  let [ctorName] := info.ctors | return none
  return (← fieldTypes? ctorName type).bind (·[idx]?)

/-- Adds to `found` the types that the variables of `pattern` denote if
`pattern` is the type `actual`. The two types are compared where both apply
the same constant to the same number of arguments, and where both are
functions and the result of `actual` does not depend on its argument. The
result of `pattern` may: the parameter of `runST` has the type
`(σ : Type) → ST σ α`, and `α` does not depend on `σ`. Nothing is found
in an unknown type. A variable keeps the first type found for it if the
later ones are compatible with it (see `compatibleTypes`). Otherwise the
code has cast one of the values, and the variable denotes `lcAny`. -/
partial def matchType (pattern actual : Expr)
    (found : Std.HashMap FVarId Expr) : Std.HashMap FVarId Expr :=
  let pattern := pattern.consumeMData
  let actual := actual.consumeMData
  match pattern with
  | .fvar x =>
    if actual.isAny || actual.isErased then found
    else
      match found[x]? with
      | none => found.insert x actual
      | some earlier =>
        if compatibleTypes earlier actual then found
        else found.insert x anyExpr
  | .forallE _ d b _ =>
    match actual with
    | .forallE _ d' b' _ =>
      if b'.hasLooseBVars then found
      else matchType b b' (matchType d d' found)
    | _ => found
  | _ =>
    match pattern.getAppFn, actual.getAppFn with
    | .const f _, .const g _ =>
      let ps := pattern.getAppArgs
      let as := actual.getAppArgs
      if f != g || ps.size != as.size then found
      else (ps.zip as).foldl (fun found (p, a) => matchType p a found) found
    | _, _ => found

/-- If `f` is the version of a function `g` without its unused parameters
(`g._redArg`, which Lean calls in place of `g`), returns `g` and, for each
argument of `f`, the index of the corresponding parameter of `g`. Otherwise
returns `f`, with its parameters in order. -/
def calledFunction (f : Name) (arity : Nat) : CoreM (Name × Array Nat) := do
  let whole := (f, Array.range arity)
  let .str g "_redArg" := f | return whole
  let some wrapper ← getMonoDecl? g | return whole
  let .code (.let call _) := wrapper.value | return whole
  let .const f' _ args := call.value | return whole
  if f' != f || args.size != arity then return whole
  let mut positions := #[]
  for arg in args do
    let .fvar x := arg | return whole
    let some i := wrapper.params.findIdx? (·.fvarId == x) | return whole
    positions := positions.push i
  return (g, positions)

/-- The type of the result of a call of `f`, whose arguments have the types
given by `types`, where the code only has `lcAny`. Lean gives that type to the
result of a function whose type depends on type parameters that it has
dropped from the call, as in `List.head!._redArg`. The type is then the
declared result type of the function, with its type parameters instantiated
as determined by the types of the arguments, and translated as in the mono
code (see `fieldTypes?`). Returns `none` if any type parameter remains
unknown. -/
def callResultType? (types : Std.HashMap FVarId Expr) (f : Name)
    (args : Array (Arg .pure)) : CoreM (Option Expr) := do
  let (g, positions) ← calledFunction f args.size
  let some decl ← getDeclAt? g .base | return none
  let mut found : Std.HashMap FVarId Expr := {}
  for arg in args, i in positions do
    let .fvar x := arg | continue
    let some param := decl.params[i]? | return none
    let some type := types[x]? | continue
    found := matchType param.type type found
  -- The type of a declaration is that of the function: its result comes
  -- after its parameters.
  let mut result := decl.type
  for param in decl.params do
    let .forallE _ _ body _ := result | return none
    result := body.instantiate1 (.fvar param.fvarId)
  result := result.headBeta.replace fun e =>
    match e with
    | .fvar x => found[x]?
    | _ => none
  if result.hasFVar then return none
  return some (← toMonoType result)

/-- The positions, among the binders of the Lean type of the constant `g`, of
the arguments of a call of `f` with `arity` arguments, if the code of `f` is
compiled from the definition of `g`. Lean's compiler creates a declaration
for a constant from the function that defines it, which it expands to the
binders of its type. It never reorders the parameters. An argument therefore
stands for the binder at its position, or at the position that the wrapper
gives it when `f` is `g` without its unused parameters (see
`calledFunction`). -/
def bindersOf? (f : Name) (arity : Nat) :
    CoreM (Option (ConstantInfo × Array Nat)) := do
  let (g, positions) ← calledFunction f arity
  return (← getEnv).find? g |>.map (·, positions)

/-- `args`, placed at `positions` among the first binders of a type, and the
new variables that stand for the other binders and for the arguments that
the code no longer has. There are at least `size` binders. -/
def atBinders (args : Array (Arg .pure)) (positions : Array Nat)
    (size := 0) : CoreM (Array Expr × Array FVarId) := do
  let size := positions.foldl (fun size i => max size (i + 1)) size
  let unknown ← (Array.range size).mapM fun _ => mkFreshFVarId
  let mut exprs := unknown.map Expr.fvar
  for arg in args, i in positions do
    if let .fvar x := arg then exprs := exprs.set! i (.fvar x)
  return (exprs, unknown)

/-- Adds to `found` the terms that the variables `unknown` of `pattern`
denote if a value of Lean type `actual` has type `pattern`. Only the
arguments of an inductive type are compared, since two applications of such a
type are equal only if their arguments are. A value of a structure that Lean
compiles to its field may have the type of that field. A variable keeps the
first term found for it if the later ones are equal to it: definitionally,
or up to universe levels, which the mono code does not have. Otherwise the
code has cast one of the values, and the variable stays unknown: it then
denotes itself in `found`. -/
partial def matchLeanType (unknown : Array FVarId) (pattern actual : Expr)
    (found : Std.HashMap FVarId Expr) : MetaM (Std.HashMap FVarId Expr) := do
  -- The type of a borrowed parameter is annotated.
  let pattern := pattern.consumeMData
  if let .fvar x := pattern then
    if !unknown.contains x then return found
    let some earlier := found[x]? | return found.insert x actual
    let withoutLevels (type : Expr) := type.replaceLevel fun _ => some .zero
    let same ← pure (earlier == pattern)
      <||> pure (withoutLevels earlier == withoutLevels actual)
      <||> Meta.withTransparency .all (Meta.isDefEq earlier actual)
    return if same then found else found.insert x pattern
  let .const typeName _ := pattern.getAppFn | return found
  let some (.inductInfo _) := (← getEnv).find? typeName | return found
  let actual ← Meta.withTransparency .all (Meta.whnf actual)
  let ps := pattern.getAppArgs
  let as := actual.getAppArgs
  if !actual.getAppFn.isConstOf typeName then
    -- The code passes, for a structure that Lean compiles to its field,
    -- that field (see `representedType`). An instance of `Inhabited α` is
    -- the default value, of type `α`.
    let some info ← hasTrivialStructure? typeName | return found
    let some fields := ctorTypeAt? (← getEnv) info.ctorName pattern
      | return found
    let some field := (getParamTypes fields)[info.fieldIdx]? | return found
    if field.hasLooseBVars then return found
    return ← matchLeanType unknown field actual found
  if ps.size != as.size then return found
  let mut found := found
  for p in ps, a in as do
    found ← matchLeanType unknown p a found
  return found

/-- The Lean type of the value of an application, if the Lean type of the
function is known: that of a constant of the program, or that of a variable.
The kernel gives an application the result type of the function, with the
arguments substituted for the binders. An argument that the code no longer
has is taken from the Lean types of the other arguments, where these
determine it (see `matchLeanType`). The type is unknown if it depends on an
argument that is not found.

A constant that is not one of the program is a computation that Lean's
compiler moved out of a declaration. Its code is a sequence of bindings, and
its Lean type is that of the variable that this code returns. -/
partial def leanResultType? (types : Types) (value : LetValue .pure) :
    CoreM (Option Expr) := do
  let some lctx := types.lean | return none
  let rec returned (types : Types) : Code .pure → CoreM (Option Expr)
    | .let d k => do
      let leanType ← leanResultType? types d.value
      returned (← types.bind d.fvarId d.binderName d.type leanType) k
    | .return x =>
      let leanType := (types.lean.bind (·.find? x)).map (·.type)
      return leanType.filter (!·.hasFVar)
    | _ => return none
  let (type, args, positions, arity) ←
    match value with
    | .const f _ args =>
      if args.isEmpty && !(← getEnv).contains f then
        let some d ← getMonoDecl? f | return none
        let (.code c, true) := (d.value, d.params.isEmpty) | return none
        return ← returned { lean := some {} } c
      let some (info, positions) ← bindersOf? f args.size | return none
      -- A call of the function without its unused parameters is a call of
      -- the function with all its parameters. The value is the result of
      -- the function, and not a function of the parameters that follow the
      -- last one used.
      let arity ←
        if info.name == f then pure args.size
        else
          let some g ← getMonoDecl? info.name | return none
          pure g.params.size
      -- The mono code has no universe levels. Those of the type stay
      -- parameters, on which no reduction depends.
      pure (info.type, args, positions, arity)
    | .fvar f args =>
      let some decl := lctx.find? f | return none
      pure (decl.type, args, Array.range args.size, args.size)
    | _ => return none
  let (exprs, unknown) ← atBinders args positions arity
  let (domains, result) := instantiateBinders type exprs
  if domains.size != exprs.size then return none
  let found ← withLeanTypes lctx do
    let mut found := {}
    for arg in args, i in positions do
      let .fvar x := arg | continue
      let some decl := lctx.find? x | continue
      found ← matchLeanType unknown domains[i]! decl.type found
    return found
  let result := result.replace fun e =>
    match e with
    | .fvar x => found.bind (·[x]?)
    | _ => none
  return if result.hasAnyFVar unknown.contains then none else some result

/-- Whether `n` is a function that Lean's compiler created for the module
that contains it: a lambda that it lifted out of a declaration (`f._lam_N`,
or `f._elam_N` before specialisation), a specialisation (`f._at_.g.spec_N`),
or one of these without its unused parameters (`_redArg`). Such a name is
not that of a constant of the program.

No code outside the module calls such a function, except a copy of a call
that Lean made by inlining a declaration of the module. Lean keeps its
specialisations, and the lambdas whose code it shares, for the module that
it is compiling. -/
def isLocalFunction (env : Environment) (n : Name) : Bool :=
  !env.contains n && created n.eraseMacroScopes
where
  created : Name → Bool
    | .str p s =>
      if s == "_redArg" then created p
      else s.startsWith "_lam_" || s.startsWith "_elam_"
        || (s.startsWith "spec_" && specialised p)
    | _ => false
  specialised : Name → Bool
    | .str p s => s == "_at_" || specialised p
    | .num p _ => specialised p
    | .anonymous => false

/-- The function of which `n` is a specialisation, if it is one. Lean names
`g._at_.f.spec_N` a function that it specialises from `g` for the declaration
`f`, which may itself be a specialisation. -/
def specialisedFunction? : Name → Option Name
  | .str p s =>
    (specialisedFunction? p).orElse fun _ =>
      if s == "_at_" then some p else none
  | .num p _ => specialisedFunction? p
  | .anonymous => none

/-- Whether `n` is a specialisation of one of the two functions of Lean's
library that replace every element of an array by a value computed from it:
`Array.mapMUnsafe.map` and `Array.mapFinIdxMUnsafe.map`. `Array.map`,
`Array.mapM`, `Array.mapIdx` and the other functions that map an array are
implemented by these two.

These functions take an array `bs` and an index `i`. They return `bs` if `i`
is the size of the array. Otherwise they read the element at `i`, compute a
value from it, store that value at `i` with `Array.uset`, and call
themselves with the new array and `i + 1`. The only call from another
function passes the array to map and the index 0. The functions declare
`bs` as an array of `NonScalar` throughout, and cast the elements.

An element that such a function reads is therefore an element of the array
of the call from the other function: the elements below `i` have been
replaced, and are not read again. For the elements read, the parameter `bs`
has the type of the argument of the calls from other functions. The call of
the function to itself is not recorded as a call (see `collect`): it passes
an array whose elements have two types. Its other arguments are the next
index and the variables that the function of the library captures, which it
passes unchanged. -/
def isArrayMap (env : Environment) (n : Name) : Bool :=
  isLocalFunction env n
    && match specialisedFunction? n.eraseMacroScopes with
      | some g =>
        g == mkPrivateNameCore `Init.Data.Array.Basic `Array.mapMUnsafe.map
          || g == mkPrivateNameCore `Init.Data.Array.Basic
            `Array.mapFinIdxMUnsafe.map
      | none => false

mutual

/-- The Lean type of the result of a call of `f` with the arguments `args`,
if `f` is a function that maps an array (see `isArrayMap`) and returns the
array itself.

Such a function returns its parameter `bs` once the index has reached the
size of the array. The call from another function passes the index 0, so
every element of the result is a value that the function stored with
`Array.uset` in an array that it passed to itself. The result is an array of
those values, if they all have one type in the Lean program. The type of the
parameter `bs` is not the type of the result: it is the type of the
elements that the function reads.

The types of the values stored depend on the type of the elements read, so
the code of `f` is examined with the types of the arguments of this call.
The result is only typed if the mono code declares it as an array of
`NonScalar`, which Lean compiles to a natural number. In a monad whose
computations are not their results, the function returns a computation. -/
partial def mappedArrayType? (types : Types) (f : Name)
    (args : Array (Arg .pure)) : M (Option Expr) := do
  if types.lean.isNone || !isArrayMap (← getEnv) f then return none
  -- A call of the function in its own code has the type of the call that is
  -- being examined.
  if (← get).mapping.contains f then return none
  let some d ← getMonoDecl? f | return none
  let .code c := d.value | return none
  if args.size != d.params.size then return none
  let .app (.const ``Array _) (.const ``Nat _) :=
      Expr.getForallBodyMaxDepth d.params.size d.type
    | return none
  let params ← ({ lean := some {} } : Types).bindParams d.params
    (argTypes types args (closed := true))
  -- The variables of a stored declaration are not distinct from those of
  -- another declaration, so its code is examined in a state of its own.
  let act : M Unit := discard <| collect params {} c
  let (_, state) ← act.run { mapping := f :: (← get).mapping }
  let some #[(_, some element)] := state.replaced | return none
  withLeanTypes {} do Meta.mkAppM ``Array #[element]

/-- Records information from the mono code that is no longer present in the
lowered code. `types` contains the types of the variables in scope, and
`known` the variables whose values are known. These include a Boolean in the
branches of a match on it, where Lean uses the variable in place of the
constant. Returns the value of the code, if known. -/
partial def collect (types : Types) (known : Std.HashMap FVarId Known)
    (c : Code .pure) : M (Option Known) := do
  let addParams (ps : Array (Param .pure)) : Types :=
    let mono := ps.foldl (init := types.mono) fun mono p =>
      mono.insert p.fvarId p.type
    { types with mono }
  match c with
  | .let d k =>
    if let some typeName ← ctorIdxType? types d.value then
      modify fun s =>
        { s with ctorIdxTypes := s.ctorIdxTypes.insert d.fvarId typeName }
    let known ←
      match knownValue known (← get).knownConsts d.value with
      | some v =>
        modify fun s => { s with known := s.known.insert d.fvarId v }
        pure (known.insert d.fvarId v)
      | none => pure known
    -- The type of a call of a function or of a local function, or of a
    -- projection, recovered from the types of its operands.
    let recovered ←
      if !hasAny d.type then pure none
      else
        match d.value with
        | .const f _ args => callResultType? types.mono f args
        | .fvar f args =>
          pure (types.mono[f]?.bind (appliedType? · args.size))
        | .proj typeName idx x =>
          match types.mono[x]? with
          | some type => projType? typeName idx type
          | none => pure none
        | _ => pure none
    let leanType ←
      match ← leanResultType? types d.value, d.value with
      | none, .const f _ args => mappedArrayType? types f args
      | leanType, _ => pure leanType
    if let some self := (← get).mapping.head? then
      match d.value with
      | .const ``Array.uset _ #[_, _, _, element, _] =>
        let type := argTypes types #[element] (closed := true)
        modify fun s => { s with stored := s.stored.insert d.fvarId type }
      | .const f _ args =>
        if f == self then
          -- The array that the function passes to itself is the result of
          -- the `Array.uset` that stores the new element.
          let stored := (← get).stored
          let arrays := args.filterMap fun arg =>
            match arg with
            | .fvar x => stored[x]?
            | _ => none
          let here := if arrays.size == 1 then arrays[0]! else #[(none, none)]
          let replaced ← mergeArgTypes {} (← get).replaced here
          modify fun s => { s with replaced := some replaced }
      | _ => pure ()
    if let (true, .const f _ args) := ((← get).recordsCalls, d.value) then
      -- A function that maps an array passes to itself an array whose
      -- elements have two types (see `isArrayMap`).
      if isLocalFunction (← getEnv) f && (← get).mapping.head? != some f then
        let calls := (← get).calls.getD {}
        let entry ← addArgTypes types args (calls.find? f) (closed := true)
        modify fun s => { s with calls := some (calls.insert f entry) }
    let types ← types.bind d.fvarId d.binderName d.type leanType recovered
    collect types known k
  | .fun d k _ =>
    discard <| collect (addParams d.params) known d.value
    collect types known k
  | .jp d k =>
    -- A join point is entered only by the jumps in the code that follows its
    -- declaration, and its parameters are the arguments of those jumps. A
    -- parameter therefore has the type that all the jumps give it.
    let result ← collect types known k
    let jumps := (← get).jumps[d.fvarId]?.getD #[]
    discard <| collect (← types.bindParams d.params jumps) known d.value
    return result
  | .jmp j args =>
    if types.lean.isSome then
      let jumps ← addArgTypes types args (← get).jumps[j]?
      modify fun s => { s with jumps := s.jumps.insert j jumps }
    return none
  | .cases cs =>
    modify fun s =>
      { s with casesTypes := s.casesTypes.insert cs.discr cs.typeName }
    for a in cs.alts do
      match a with
      | .alt ctorName ps k _ =>
        let known :=
          if ctorName == ``Bool.true then known.insert cs.discr (.bool true)
          else if ctorName == ``Bool.false then
            known.insert cs.discr (.bool false)
          else known
        let types ← addFields types cs.discr ctorName ps
        discard <| collect (← types.inAlt cs.discr ctorName ps) known k
      | .default k | .ctorAlt _ k _ => discard <| collect types known k
    return none
  | .return x => return known[x]?
  | _ => return none

end

/-- The types of the parameters of the declaration `d`, with their types in
the Lean program where these are known.

They are known for a declaration whose code is compiled from the definition
of a constant: each parameter is a binder of the type of the constant (see
`bindersOf?`). As a check of that correspondence, the types are only used if
Lean's conversions turn each into the type that the parameter has in the
mono code.

A parameter of a function that Lean's compiler created for the module has
the type of the arguments of its calls, if all the calls recorded agree (see
`recordCalls`). These are all the calls of the function (see
`isLocalFunction`). The agreement of the calls is required because Lean
uses one function for two lambdas that have the same mono code, and the same
mono code can compute the constructor indices of two different types. -/
def declTypes (d : Decl .pure) : M Types := do
  if isLocalFunction (← getEnv) d.name then
    let calls := ((← get).calls.bind (·.find? d.name)).getD #[]
    return ← ({ lean := some {} } : Types).bindParams d.params calls
  let plain : Types :=
    { mono := d.params.foldl (fun mono p => mono.insert p.fvarId p.type) {},
      lean := some {} }
  let some (info, positions) ← bindersOf? d.name d.params.size
    | return plain
  let (args, unknown) ← atBinders (d.params.map (.fvar ·.fvarId)) positions
  let (domains, _) := instantiateBinders info.type args
  let mut types : Types := { lean := some {} }
  for p in d.params, i in positions do
    let some lctx := types.lean | return plain
    let leanType := domains[i]?.filter (!·.hasAnyFVar unknown.contains)
    if let some leanType := leanType then
      let mono ← withLeanTypes lctx do toMonoType (← toLCNFType leanType)
      if mono != some p.type.consumeMData then return plain
    types ← types.bind p.fvarId p.binderName p.type leanType
  return types

/-- Records, in `calls`, the types of the arguments of the calls of the
functions that Lean's compiler created for the module (see
`isLocalFunction`), in all the declarations `names` of the module. The types
of the arguments in the code of such a function depend on the types of its
own parameters, so its code is examined once a call of it has been recorded,
and again until no type changes. A type only changes to `none`. The code of
a function that no declaration calls is never run, and is not examined.
Neither is a computation that Lean's compiler moved out of a declaration,
whose calls are copies of calls in the code stored for that declaration. -/
def recordCalls (names : Array Name) : M Unit := do
  let env ← getEnv
  let examine (n : Name) : M Unit := do
    let some d ← getMonoDecl? n | return
    let .code c := d.value | return
    if d.params.isEmpty && !env.contains n then return
    -- The variables of a stored declaration are not distinct from those of
    -- another declaration, so only `calls` is kept of the state.
    let act : M Unit := do discard <| collect (← declTypes d) {} c
    let mapping := if isArrayMap env n then [n] else []
    let (_, state) ← act.run
      { calls := (← get).calls, recordsCalls := true, mapping }
    modify fun s => { s with calls := state.calls }
  modify fun s => { s with calls := some {} }
  let (created, others) := names.partition (isLocalFunction env)
  others.forM examine
  repeat
    let before := ((← get).calls.getD {}).toList
    for n in created do
      if ((← get).calls.getD {}).contains n then examine n
    if ((← get).calls.getD {}).toList == before then break

/-- Records the information of `collect` for the code `c` of the declaration
`d`. The types of the Lean program, and for a function that Lean's compiler
created the types of the arguments of its calls, are consulted only if the
mono types leave a constructor index without its type, or with a type of
the runtime (see `ctorIdxType?`). A declaration for which they suffice is
therefore exported from them alone. -/
def collectDecl (d : Decl .pure) (c : Code .pure) : M (Option Known) := do
  let mono := d.params.foldl (fun mono p => mono.insert p.fvarId p.type) {}
  let result ← collect { mono } {} c
  let isLost := (← get).ctorIdxTypes.fold (init := false) fun isLost _ type =>
    isLost || type == ``lcAny || isRuntimeBuiltinType type
  if !isLost then return result
  let env ← getEnv
  if isLocalFunction env d.name && (← get).calls.isNone then
    if let some modIdx := env.getModuleIdxFor? d.name then
      let decls := monoExt.getModuleIREntries env modIdx
        ++ monoExt.getModuleEntries env modIdx
      let names : NameSet := decls.foldl (·.insert ·.name) {}
      recordCalls names.toArray
  collect (← declTypes d) {} c

end LcnfExport
