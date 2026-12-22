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
check rejects a declaration that applies such a function to two types whose
representations differ. It also rejects an application of `unsafeCast` to
two types whose representations cannot be compared. A cast by a proof of
equality between two such types is rejected only if the proof depends on
`sorry` or on an axiom other than Lean's three standard axioms: any other
proof shows that the two types are equal.

LEAN-SEMANTIC-DIFFERENCES.md defines "the same representation", and lists
the casts that the check accepts and those that it cannot detect.
-/

open Lean Meta

namespace LcnfExport

/-- The properties of a type on which the translator and the runtime rely
to read a value of the type. -/
inductive Rep where
  /-- The type of types or of proofs. Lean's compiler erases the value. -/
  | erased
  /-- A type whose values Lean code cannot inspect (see `opaque?`): the
  constant that makes it opaque, and the arguments of that constant that
  are not proofs. -/
  | opaque (head : Name) (args : Array Rep)
  /-- A type of functions. -/
  | fn (dom cod : Rep)
  /-- An inductive type or a type of the runtime, with those of its
  parameters that are types and those of its indices that are not proofs.
  A parameter that is a value can select the type of a field
  (`structure Entry (b : Bool) where item : Pick b`). If the type has such
  a parameter, `fields` are the representations of the fields of its
  constructors for the parameters of this application. -/
  | data (type : Name) (args fields : Array Rep)
  /-- A type that is not known where it is written: a type variable, or a
  type computed from a value. `head` is the variable or the function, and
  `args` are its arguments that are not proofs. An argument that is a value
  is itself an `unknown` without arguments. -/
  | unknown (head : Expr) (args : Array Rep)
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

/-- The result of the comparison of the representations of two types. The
result is `unknown` if the comparison depends on a type that is not known
where the cast is written. -/
inductive Verdict where
  | same | unknown | differ
  deriving BEq, Inhabited

/-- The verdict for a pair of types, from the verdicts for their parts. -/
def Verdict.and : Verdict → Verdict → Verdict
  | .differ, _ | _, .differ => .differ
  | .unknown, _ | _, .unknown => .unknown
  | .same, .same => .same

/-- Compares two representations. An opaque type has the representation of
every other type, because its values are not inspected. Two applications of
one opaque type are compared as two types that are not known, which are the
same only if their heads and their arguments are. -/
partial def Rep.compare : Rep → Rep → Verdict
  | .opaque f as, .opaque g bs =>
    if f != g then .same
    else if as.size != bs.size || compareArgs as bs != .same then .unknown
    else .same
  | .opaque .., _ | _, .opaque .. => .same
  | .erased, .erased => .same
  | .fn d c, .fn d' c' => (d.compare d').and (c.compare c')
  | .data n as fs, .data m bs gs =>
    if n != m || as.size != bs.size then .differ
    -- Two lists of fields of different lengths end at different types.
    else if fs.size != gs.size then .unknown
    else (compareArgs as bs).and (compareArgs fs gs)
  | .unknown f as, .unknown g bs =>
    -- A function that computes a type can give the same type for two
    -- different arguments.
    if f == g && as.size == bs.size && compareArgs as bs == .same then .same
    else .unknown
  | .unknown .., _ | _, .unknown .. => .unknown
  | _, _ => .differ
where
  compareArgs (as bs : Array Rep) : Verdict :=
    (as.zip bs).foldl (fun v (a, b) => v.and (a.compare b)) .same

/-- The weak head normal form of a type, as Lean's compiler computes it
(`toLCNFType`): every definition is unfolded, including an irreducible
one. -/
partial def whnfEta (type : Expr) : MetaM Expr := do
  let type ← withTransparency .all (whnf type)
  let type' := type.eta
  if type' != type then whnfEta type' else return type

/-- The name and the arguments of the opaque type that a type in weak head
normal form is, if Lean code cannot inspect the values of the type. The
type is declared with `opaque` or `axiom`, or is a component of such a
constant (as `Dynamic`, which is a component of `DynamicPointed`), or is one
of the two types that Lean declares as placeholders for any boxed value.
The name of a component is the name of the constant followed by the
structure and the index of each projection. The arguments are those of the
constant, then those of each projection. -/
partial def opaque? (env : Environment) (type : Expr) :
    Option (Name × Array Expr) :=
  match type.getAppFn with
  | .proj record index value => do
    let (name, args) ← opaque? env value
    return ((name ++ record).num index, args ++ type.getAppArgs)
  | .const n _ =>
    if n == ``NonScalar || n == ``PNonScalar then some (n, #[])
    else if env.find? n matches some (.opaqueInfo _) | some (.axiomInfo _)
    then some (n, type.getAppArgs)
    else none
  | _ => none

/-- The type `T`, if `n` is the type `T._impl` by which Lean implements a
type `T` that has computed fields (see CastExceptions.lean). -/
def implemented (n : Name) : CoreM Name := do
  let .str t "_impl" := n | return n
  return if ← hasComputedFields t then t else n

/-- The representation of a type. A structure that Lean's compiler
represents as its only field (`hasTrivialStructure?`) has the representation
of that field. -/
partial def repOf (type : Expr) (visiting : List Expr := [])
    (depth : Nat := 0) : MetaM Rep := do
  if ← isProp type then return .erased
  let type ← whnfEta type
  let env ← getEnv
  if let some (n, args) := opaque? env type then
    return .opaque n (← allArgs args)
  match type with
  | .sort _ => return .erased
  | .forallE n d b bi =>
    let dom ← repOf d visiting depth
    withLocalDecl n bi d fun x => do
      match ← repOf (b.instantiate1 x) visiting (depth + 1) with
      | .erased => return .erased
      -- The bound variable is named after the number of enclosing function
      -- types, so that two equal dependent function types are the same.
      | cod => return .fn dom (cod.replace x (mkConst (.num `_bound depth)))
  | _ =>
    let head := type.getAppFn
    let args := type.getAppArgs
    let .const n us := head | return .unknown head (← allArgs args)
    -- A quotient is represented as a value of the type that it divides.
    if n == ``Quot && args.size == 2 then
      return ← repOf args[0]! visiting depth
    let some (.inductInfo _) := env.find? n
      | return .unknown head (← allArgs args)
    let trivial? ← Compiler.LCNF.hasTrivialStructure? n
    -- A structure with a type parameter that the type of its field does
    -- not mention is not replaced by that field: `ST.Ref σ α` contains a
    -- pointer of an opaque type, and its accessors read an `α`.
    let trivial? ← trivial?.filterM fun info => do
      let ctor ← getConstInfoCtor info.ctorName
      let field := binderType ctor.type (info.numParams + info.fieldIdx)
      (Array.range info.numParams).allM fun i => do
        let mentioned :=
          field.hasLooseBVar (info.fieldIdx + info.numParams - 1 - i)
        return mentioned || (← typeArgs #[args[i]!]).isEmpty
    match trivial? with
    | none =>
      -- The fields are those of `T` for a type `T._impl`.
      let n ← implemented n
      let some (.inductInfo ind) := env.find? n
        | return .unknown head (← allArgs args)
      let params := args[*...ind.numParams].toArray
      let fields ←
        if ← params.anyM isValue then fieldReps ind us params
        else pure #[]
      -- An index that is a value can select the types of the fields too
      -- (`HList [Shape]`). It is compared as a whole.
      let indices ← allArgs args[ind.numParams...*]
      return .data n ((← typeArgs params) ++ indices) fields
    | some info =>
      let ctor ← getConstInfoCtor info.ctorName
      let fields ← instantiateForall (ctor.instantiateTypeLevelParams us)
        args[*...info.numParams]
      forallBoundedTelescope fields (some (info.fieldIdx + 1)) fun xs _ => do
        repOf (← inferType xs[info.fieldIdx]!) visiting depth
where
  /-- Whether an argument of a type is a value. A proof, a proposition, a
  predicate, a type and a function to types are not.

  The type of the argument is not reduced if it is a proposition or belongs
  to `Type`. Lean's compiler does not reduce the statement of a proof, and
  an argument whose type belongs to `Type` is a value, a proposition or a
  predicate, whatever its type reduces to. A proposition or a predicate is
  then treated as a value. -/
  isValue (arg : Expr) : MetaM Bool := do
    let type ← inferType arg
    if ← isProp type then return false
    if let .sort u ← inferType type then
      if u.isEquiv Level.one then return true
    return !(← isTypeFormerType type)
  /-- The representations of the arguments that are types. An argument that
  is a function to types is compared as a whole. With `values`, an argument
  that is a value is compared as a whole too. Proofs, propositions and
  predicates are omitted. -/
  typeArgs (args : Array Expr) (values := false) : MetaM (Array Rep) :=
    args.filterMapM fun arg => do
      let type ← inferType arg
      if ← isProp type then return none
      else if ← isValue arg then
        return if values then some (.unknown arg #[]) else none
      else if ← Compiler.LCNF.isPropFormerType type then return none
      else if (← whnfD type).isSort then
        return some (← repOf arg visiting depth)
      else return some (.unknown (← whnfEta arg) #[])
  /-- The type of the binder at a position of a constructor's type. -/
  binderType (type : Expr) (position : Nat) : Expr :=
    match type, position with
    | .forallE _ d _ _, 0 => d
    | .forallE _ _ b _, position + 1 => binderType b position
    | _, _ => type
  /-- The arguments of a variable, or of a function that computes a type
  from a value. A value can select the representation of such a type. -/
  allArgs (args : Array Expr) : MetaM (Array Rep) :=
    typeArgs args (values := true)
  /-- The representations of the fields of the constructors of an inductive
  type that are values, for given parameters. Under a type that is being
  examined, the same type with the same parameters has no fields of its
  own, and with other parameters it is not known. -/
  fieldReps (ind : InductiveVal) (us : List Level) (params : Array Expr) :
      MetaM (Array Rep) := do
    let applied := mkAppN (.const ind.name us) params
    if visiting.contains applied then return #[]
    if visiting.any (·.getAppFn.isConstOf ind.name) then
      return #[.unknown applied #[]]
    let mut reps := #[]
    for ctorName in ind.ctors do
      let ctor ← getConstInfoCtor ctorName
      let type ← instantiateForall (ctor.instantiateTypeLevelParams us) params
      reps := reps ++ (← forallBoundedTelescope type (some ctor.numFields)
        fun xs _ => do
          let fields ← xs.filterMapM fun x => do
            if ← isValue x then
              let type ← inferType x
              return some (← repOf type (applied :: visiting) depth)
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

A declaration that such a constant implements (`@[implemented_by]`) is a
cast too. An application of such a declaration is then checked as an
application of the cast. `fuel` bounds the number of declarations that are
followed. -/
def castFnOf (env : Environment) (n : Name) (fuel : Nat := 8) :
    Option CastFn :=
  match castFns.lookup n, fuel with
  | some fn, _ => some fn
  | none, 0 => none
  | none, fuel + 1 => do
    -- The implementation has the type of the declaration.
    if let some impl := Compiler.getImplementedBy? env n then
      if let some fn := castFnOf env impl fuel then return fn
    let info ← env.find? n
    -- The value of a theorem is a proof.
    if info matches .thmInfo _ then failure
    let (params, body) := body 0 (← info.value? (allowOpaque := true))
    let .const f _ := body.getAppFn | failure
    let fn ← castFnOf env f fuel
    let args := body.getAppArgs
    if args.size != fn.arity then failure
    let .bvar i := args[fn.value]! | failure
    if i >= params then failure
    return { fn with value := params - 1 - i, arity := params }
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

/-- Calls `k` for each application of a cast (see `castFnOf`) in the term
`e`, with the name and the description of the function, its arguments, the
type of the value and its type after the cast. An application with fewer
arguments than `arity` is examined as if it were applied to variables.
Types are not visited, because they are erased. -/
partial def forEachCast (e : Expr)
    (k : Name → CastFn → Array Expr → Expr → Expr → MetaM Unit) :
    MetaM Unit := do
  let env ← getEnv
  if (e.find? (castFn? env · |>.isSome)).isNone then return
  let rec visit (e : Expr) : StateRefT (Std.HashSet Expr) MetaM Unit := do
    match e with
    | .app .. | .const .. =>
      -- A term that elaboration shares is visited once.
      if (← get).contains e then return
      modify (·.insert e)
      let f := e.getAppFn
      let args := e.getAppArgs
      match castFn? env f with
      | some (name, fn) =>
        let applied (args : Array Expr) : MetaM Unit := do
          let args := args[*...fn.arity].toArray
          k name fn args (← inferType args[fn.value]!)
            (← inferType (mkAppN f args))
        if args.size >= fn.arity then applied args
        else
          let missing := fn.arity - args.size
          forallBoundedTelescope (← inferType e) (some missing) fun xs _ =>
            if xs.size == missing then applied (args ++ xs) else pure ()
      | none => if !f.isConst then visit f
      args.forM visit
    | .lam .. => lambdaTelescope e fun _ body => visit body
    | .letE n type value body _ =>
      visit value
      withLetDecl n type value fun x => visit (body.instantiate1 x)
    | .mdata _ e | .proj _ _ e => visit e
    | _ => return
  (visit e).run' {}

/-- The option of `ocamlopt` that accepts the casts that the check
rejects, and the argument by which the driver passes it to the exporter. -/
def allowCastsOption : String := "-lean-allow-unsafe-casts"
def allowCastsArg : String := "--allow-unsafe-casts"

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
states. -/
def standardAxioms : List Name :=
  [``propext, ``Quot.sound, ``Classical.choice]

/-- For the constants examined so far, whether each depends on `sorry` or
on an axiom that is not standard. -/
abbrev Axioms := IO.Ref (Std.HashMap Name Bool)

mutual

/-- Whether a term depends on `sorry` or on an axiom that is not one of
`standardAxioms`, directly or through the constants to which it refers. -/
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
    | some (.axiomInfo _) => pure !(standardAxioms.contains n)
    | some info =>
      usesOtherAxiom cache env info.type
        <||> (match info.value? (allowOpaque := true) with
          | some value => usesOtherAxiom cache env value
          | none => pure false)
        <||> (match info with
          | .inductInfo ind =>
            ind.ctors.anyM (constUsesOtherAxiom cache env)
          | _ => pure false)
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
definition. In the second case, a cast by a proof is only rejected if one
of its arguments, other than the value and the types, depends on `sorry`
or on an axiom that is not standard: a proof that does not, such as a
hypothesis of a `match`, shows that the two types are equal. A hypothesis
that is a parameter of the declaration is supplied by the caller, and is
not examined here. -/
def rejectedCast? (axioms : Axioms) (n : Name) :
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
    if (← rejected.get).isSome || src == dst then return
    -- Each type is printed on one line.
    let printed (type : Expr) : MetaM String :=
      return (← ppExpr type).pretty (width := 100000)
    -- A type that Lean cannot reduce within its limits cannot be compared.
    let verdict ← tryCatchRuntimeEx
      (do return (← repOf src).compare (← repOf dst)) fun e => do
        throwError "the check of casts cannot compare the types \
          {← printed src} and {← printed dst} of an application of \
          {.ofConstName name}: {e.toMessageData}"
    if verdict == .same then return
    if verdict == .unknown then
      if ← sameType src dst then return
    -- The proof is made by the function, if it is a definition, from its
    -- arguments other than the value and the types.
    let proved ← (pure fn.byProof)
      <&&> notM (constUsesOtherAxiom axioms env name)
      <&&> notM ((args.zipIdx.filter (·.2 != fn.value)).anyM fun arg => do
        if ← isTypeFormerType (← inferType arg.1) then return false
        usesOtherAxiom axioms env arg.1)
    if verdict == .unknown then
      if proved || (← isComputedFieldsCast n src dst) then return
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
        `sorry` nor on an axiom other than Lean's standard axioms. Either \
        this code cannot be reached, or the check of casts is wrong about \
        these two types, which is a defect to report."
      else
        " The proof that the two types are equal depends on `sorry` or on \
        an axiom other than Lean's standard axioms, so it does not show \
        that they are."
    rejected.set <| some m!"{.ofConstName name} changes the type of a \
      value from {← printed src} to {← printed dst}. {reason}{proof} \
      Remove the cast, or pass {allowCastsOption} to ocamlopt, which \
      accepts such casts: the behaviour of the program is then undefined \
      where it reads the value."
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
  let axioms ← IO.mkRef {}
  let mut unused := exceptions
  for n in data.constNames do
    if let some reason ← referenceNotCompiled? notCompiled n then
      inDecl modName n (throwError reason)
    if allowed then continue
    -- A failure of Lean while a declaration is examined is an error that
    -- names the declaration.
    let rejected? ← inDecl modName n <|
      tryCatchRuntimeEx (rejectedCast? axioms n).run' fun e =>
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
