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
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- The type whose constructor index a mono value computes. Lean implements
`T.ctorIdx` as `getObjTagNat`, which returns the tag of the object, and
inlines it. The type is that of the argument. Types implemented by the
runtime are left to the runtime. -/
def ctorIdxType? (types : Std.HashMap FVarId Expr) :
    LetValue .pure → Option Name
  | .const ``getObjTagNat _ #[_, .fvar x] _ =>
    match (types[x]?.map (·.getAppFn) : Option Expr) with
    | some (.const typeName _) =>
      if isRuntimeBuiltinType typeName then none else some typeName
    | _ => none
  | _ => none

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

/-- The type to give a variable whose type in the mono code is `declared`,
when the surrounding code shows it to have type `recovered`. The result is
`recovered` if it is more informative, that is if `declared` is `lcAny` and
`recovered` is known (see `isKnownType`), or if `declared` mentions `lcAny`
and `recovered` does not. Otherwise the result is `declared`, which is never
replaced by a less informative type. -/
def refine (env : Environment) (declared : Expr) : Option Expr → Expr
  | some recovered =>
    if (declared.isAny && isKnownType env recovered)
        || (hasAny declared && !hasAny recovered) then recovered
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

/-- `types` extended with the fields `ps` of the alternative for a constructor
in a match on `discr`. When Lean generates the match itself, for a projection,
it replaces with `lcAny` any part of the type of a field that mentions a
parameter of the inductive type. For example, the second component of a
`Nat × Paint` becomes `lcAny`, and a field `α → β` of a structure `Env α β`
becomes `lcAny → lcAny`. Such a field is given the type that the constructor
gives it at the type of `discr`, if that type is more informative (see
`refine`). The types of the values that the code computes from the field are
then known (see `ctorIdxType?`). -/
def addFields (types : Std.HashMap FVarId Expr) (discr : FVarId)
    (ctorName : Name) (ps : Array (Param .pure)) :
    CoreM (Std.HashMap FVarId Expr) := do
  let declared :=
    ps.foldl (init := types) fun types p => types.insert p.fvarId p.type
  if !ps.any (hasAny ·.type) then return declared
  let some discrType := types[discr]? | return declared
  let some fields ← fieldTypes? ctorName discrType | return declared
  if fields.size != ps.size then return declared
  let env ← getEnv
  let mut out := declared
  for p in ps, field in fields do
    out := out.insert p.fvarId (refine env p.type (some field))
  return out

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
functions whose result does not depend on their argument. A variable keeps
the first type found for it, and nothing is found in an unknown type. -/
partial def matchType (pattern actual : Expr)
    (found : Std.HashMap FVarId Expr) : Std.HashMap FVarId Expr :=
  let pattern := pattern.consumeMData
  let actual := actual.consumeMData
  match pattern with
  | .fvar x =>
    if actual.isAny || actual.isErased || found.contains x then found
    else found.insert x actual
  | .forallE _ d b _ =>
    match actual with
    | .forallE _ d' b' _ =>
      if b.hasLooseBVars || b'.hasLooseBVars then found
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

/-- Records information from the mono code that is no longer present in the
lowered code. `types` contains the types of the variables in scope, and
`known` the variables whose values are known. These include a Boolean in the
branches of a match on it, where Lean uses the variable in place of the
constant. Returns the value of the code, if known. -/
partial def collect (types : Std.HashMap FVarId Expr)
    (known : Std.HashMap FVarId Known) (c : Code .pure) :
    M (Option Known) := do
  let addParams (ps : Array (Param .pure)) :=
    ps.foldl (init := types) fun types p => types.insert p.fvarId p.type
  match c with
  | .let d k =>
    if let some typeName := ctorIdxType? types d.value then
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
        | .const f _ args => callResultType? types f args
        | .fvar f args => pure (types[f]?.bind (appliedType? · args.size))
        | .proj typeName idx x =>
          match types[x]? with
          | some type => projType? typeName idx type
          | none => pure none
        | _ => pure none
    let type := refine (← getEnv) d.type recovered
    collect (types.insert d.fvarId type) known k
  | .jp d k | .fun d k _ =>
    discard <| collect (addParams d.params) known d.value
    collect types known k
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
        discard <| collect (← addFields types cs.discr ctorName ps) known k
      | .default k | .ctorAlt _ k _ => discard <| collect types known k
    return none
  | .return x => return known[x]?
  | _ => return none

end LcnfExport
