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

/-
The OxCaml interface of a Lean module, which LcnfExport.lean writes beside the
module's code.

Lean values are represented as OxCaml would represent values of the
corresponding OxCaml types, so the types of the exported declarations can be
written down for OxCaml clients. Types are translated from the Lean types of
the declarations, following the reductions and erasures performed by the Lean
compiler ([toLCNFType], [toMonoType] and [toImpureType]). Anything whose
representation is not known to match an OxCaml type becomes [Obj.t].

The choices made here also determine the shape of the unit. The declarations
that have values in the interface are the roots of the unit. The units whose
types the interface names are among the dependencies of the unit. The type of
[main] in the interface determines how a program runs it.
-/
import Lean
open Lean Compiler LCNF

namespace LcnfInterface

/-- The name of the OxCaml compilation unit for a Lean module. This consists of
the components of the module name separated by double underscores, as Dune
names the modules of a library. For example, [Init.Data.List.Basic] becomes
[Init__Data__List__Basic]. -/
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

/-- The [IO] action that computes the value of a declaration, if the
declaration was made with [initialize]. -/
def initFn? (n : Name) : CoreM (Option Name) := do
  let env ← getEnv
  return getInitFnNameFor? env n <|> getBuiltinInitFnNameFor? env n

/-- OxCaml types. -/
inductive Ty where
  | var (name : String)
  | con (name : String) (args : List Ty)
  | arrow (dom cod : Ty)
  | tuple (tys : List Ty)
  /-- Types, proofs and other terms that are erased at run time. OxCaml
  callers pass [()] for them. -/
  | erased
  /-- The "world" token of [ST] and [IO], which is passed as [()] and never
  stored. -/
  | void
  | obj
  deriving Inhabited

def paren (b : Bool) (s : String) : String := if b then s!"({s})" else s

/-- [prec] is 0 where an arrow may appear, 1 where a tuple may appear, and 2
otherwise. -/
partial def Ty.print (prec : Nat) : Ty → String
  | .var n => "'" ++ n
  | .con n [] => n
  | .con n [a] => s!"{a.print 2} {n}"
  | .con n as => s!"({", ".intercalate (as.map (·.print 0))}) {n}"
  | .arrow a b => paren (prec > 0) s!"{a.print 1} -> {b.print 0}"
  | .tuple ts => paren (prec > 1) (" * ".intercalate (ts.map (·.print 2)))
  | .erased | .void => "unit"
  | .obj => "Obj.t"

partial def Ty.hasObj : Ty → Bool
  | .obj => true
  | .con _ as | .tuple as => as.any hasObj
  | .arrow a b => a.hasObj || b.hasObj
  | .var _ | .erased | .void => false

def Ty.isErased : Ty → Bool
  | .erased | .void => true
  | _ => false

/-- The keywords of OxCaml ([all_keywords] in parsing/lexer.mll), and a few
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
include the types of unboxed constructor fields (see [scalarTy]), for which a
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

/-- [s] if it is an uppercase OxCaml identifier, otherwise [s] prefixed with
[C]. -/
def capitalIdent (s : String) : String :=
  if s.front.isUpper then s else "C" ++ s

def upperIdent (n : Name) : String :=
  let s := lowerIdent [] n
  if s.front.isLower then s.capitalize else capitalIdent s

/-- [s], or [s] with the first numeric suffix that makes [used] false. -/
def fresh (used : String → Bool) (s : String) : String := Id.run do
  if !used s then return s
  let mut i := 2
  while used s!"{s}_{i}" do i := i + 1
  return s!"{s}_{i}"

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

/-- An inductive type of the module that has an OxCaml type declaration.
[vars] has an entry for each parameter of the inductive type, which is the
name of the corresponding OxCaml type parameter, if there is one. Only
parameters that are types have one. -/
structure TypeEntry where
  name : String
  vars : Array (Option String)

structure MliState where
  /-- [none] for the types that cannot be declared. -/
  types : Std.HashMap Name (Option TypeEntry) := {}
  typeNames : Std.HashSet String := {}
  ctorNames : Std.HashSet String := {}
  /-- Declarations of variants and records, which form one recursive group. -/
  datas : Array String := #[]
  /-- Abbreviations, which only refer to the types in [datas]. -/
  aliases : Array String := #[]
  /-- The types declared by the interfaces of other units. -/
  foreign : Std.HashMap Name TypeEntry := {}
  foreignModules : Std.HashSet Nat := {}

structure MliContext where
  modIdx : ModuleIdx
  /-- The type variables in scope. -/
  vars : List (FVarId × String) := []
  /-- Whether binders of types should become type variables. This is only the
  case on the spine of the type of a declaration, as OxCaml types are
  prenex. -/
  bind : Bool := false
  /-- Whether to expand the abbreviations of the module instead of naming
  them (in type declarations). -/
  expand : Bool := false
  depth : Nat := 0

abbrev TyM := ReaderT MliContext (StateRefT MliState MetaM)

/-- As in [toLCNFType]. -/
partial def whnfEta (type : Expr) : MetaM Expr := do
  let type ← Meta.withTransparency .all (Meta.whnf type)
  let type' := type.eta
  if type' != type then whnfEta type' else return type

def isTypeBinder (type : Expr) : MetaM Bool := do
  match ← whnfEta type with
  | .sort .zero => return false
  | .sort _ => return true
  | _ => return false

/-- The trivial structure information of a type, if it can be determined.
[toImpure] treats more structures as trivial than [toMono] does. -/
def trivialStructure? (n : Name) :
    CoreM (Option (Option TrivialStructureInfo)) := do
  try
    match ← hasTrivialImpureStructure? n with
    | some info => return some (some info)
    | none => return some (← hasTrivialStructure? n)
  catch _ => return none

/-- Whether an inductive type has [computed_field]s, whose values Lean stores
in the blocks of the type. Lean builds these blocks with the constructors of
another type, which have the values as extra fields, and matches on them
through an overridden [casesOn] (as in [toMono]). The constructors of the type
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

/-- Whether all constructors of a type have a layout that can be described. -/
def hasSimpleLayout (info : InductiveVal) : CoreM Bool := do
  try
    for c in info.ctors do
      let layout ← getCtorLayout c
      if layout.fieldInfo.any (· matches .spilled ..) then return false
      if isTooWide layout.ctorInfo then return false
    return true
  catch _ => return false

def typeParams (vars : Array (Option String)) : String :=
  match vars.toList.filterMap id with
  | [] => ""
  | [v] => s!"'{v} "
  | vs => s!"({", ".intercalate (vs.map ("'" ++ ·))}) "

/-- The OxCaml type parameters of an inductive type: one for each of its
parameters that is a type. -/
def typeVars (info : InductiveVal) : MetaM (Array (Option String)) :=
  Meta.forallBoundedTelescope info.type (some info.numParams) fun ps _ => do
    let mut vars : Array (Option String) := #[]
    for p in ps do
      if ← isTypeBinder (← Meta.inferType p) then
        let used s := vars.contains (some s)
        vars := vars.push (some (tyVarName used (← p.fvarId!.getUserName)))
      else vars := vars.push none
    return vars

/-- The inductive types of a module that its interface declares as variants,
records or abstract types, sorted by name. -/
def declaredTypes (modIdx : ModuleIdx) :
    CoreM (Array (Name × InductiveVal)) := do
  let env ← getEnv
  let mut out := #[]
  for n in moduleConstants env modIdx do
    let some (.inductInfo info) := env.find? n | continue
    if env.getModuleIdxFor? n != some modIdx then continue
    if isRuntimeBuiltinType n || info.numIndices != 0 || info.isUnsafe then
      continue
    let some none ← trivialStructure? n | continue
    if hasComputedFields env n || (← hasSimpleLayout info) then
      out := out.push (n, info)
  return out.qsort fun a b => Name.lt a.1 b.1

/-- A name for the OxCaml type of a Lean type, distinct from those in
[used]. -/
def typeIdent (used : String → Bool) (n : Name) : String :=
  fresh used (lowerIdent (keywords ++ reservedTypes) n)

/-- The types of [declaredTypes], with the names given to them by the interface
of the module. That interface declares them under these names, before any
other type, and the interfaces of other units refer to them by these
names. -/
def declaredTypeNames (modIdx : ModuleIdx) :
    CoreM (Array (Name × InductiveVal × String)) := do
  let mut used : Std.HashSet String := {}
  let mut out := #[]
  for (n, info) in ← declaredTypes modIdx do
    let name := typeIdent used.contains n
    used := used.insert name
    out := out.push (n, info, name)
  return out

/-- Records the types declared by the interface of another unit. -/
def loadForeignTypes (modIdx : ModuleIdx) (unit : String) : TyM Unit := do
  if (← get).foreignModules.contains modIdx.toNat then return
  let mut entries := #[]
  for (n, info, name) in ← declaredTypeNames modIdx do
    entries :=
      entries.push (n, { name := s!"{unit}.{name}", vars := ← typeVars info })
  modify fun s =>
    { s with
      foreignModules := s.foreignModules.insert modIdx.toNat
      foreign := entries.foldl (fun m (n, e) => m.insert n e) s.foreign }

/-- Declares a type of the module under [name], or under a new name. -/
def registerType (n : Name) (info : InductiveVal)
    (name? : Option String := none) : TyM TypeEntry := do
  let vars ← typeVars info
  let name := name?.getD (typeIdent (← get).typeNames.contains n)
  let entry := { name, vars }
  modify fun s =>
    { s with
      types := s.types.insert n (some entry)
      typeNames := s.typeNames.insert name }
  return entry

def ctorName (typeName : String) (n : Name) : TyM String := do
  -- The name of a constructor generated by a macro ends with a number.
  let last := match n.eraseMacroScopes with
    | .str _ s => s
    | .num _ i => toString i
    | .anonymous => ""
  let short := upperIdent (.str .anonymous last)
  let used := (← get).ctorNames.contains
  let trimmed := (typeName.toList.reverse.dropWhile (· == '_')).reverse
  let typeName := String.ofList (trimmed.dropWhile (· == '_'))
  let prefixed := capitalIdent s!"{typeName.capitalize}_{snake short}"
  let name := if used short then fresh used prefixed else short
  modify fun s => { s with ctorNames := s.ctorNames.insert name }
  return name

/-- The OxCaml type of an unboxed constructor field. Such fields are stored
unboxed, after the others. The names used here are in [reservedTypes], as are
[float] and [int], of which [float#] and [int#] are the unboxed versions. -/
def scalarTy (type : Expr) : Ty :=
  match type with
  | .const ``UInt64 _ => .con "int64_u" []
  | .const ``USize _ => .con "nativeint_u" []
  | .const ``Float _ => .con "float#" []
  | .const ``Float32 _ => .con "float32_u" []
  | _ => .con "int#" []

mutual

/-- The OxCaml type of the values of a Lean type. -/
partial def toTy (type : Expr) : TyM Ty := do
  if ← Meta.isProp type then return .erased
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
      -- As in [toMonoType], functions returning something erased are erased.
      match ← withReader (fun c => { c with vars })
          (toTy (b.instantiate1 x)) with
      | .erased => return .erased
      | cod => return .arrow dom cod
  | .proj ``Subtype 0 (.app (.const ``ST.Internal.Void.nonemptyType _) _) =>
    return .void
  | .fvar x =>
    match (← read).vars.lookup x with
    | some v => return .var v
    | none => return .obj
  | _ =>
    match type.getAppFn with
    | .const c us => constTy c us type.getAppArgs
    | _ => return .obj

partial def constTy (c : Name) (us : List Level) (args : Array Expr) :
    TyM Ty := do
  let arg (i : Nat) : TyM Ty :=
    withReader (fun c => { c with bind := false }) (toTy args[i]!)
  match c, args.size with
  | ``Nat, 0 => return .con "Lean_types.Nat.t" []
  | ``Int, 0 => return .con "Lean_types.Int.t" []
  | ``Char, 0 => return .con "Lean_types.Char.t" []
  | ``ByteArray, 0 => return .con "Lean_types.Byte_array.t" []
  | ``FloatArray, 0 => return .con "Lean_types.Float_array.t" []
  | ``String, 0 => return .con "string" []
  | ``UInt8, 0 | ``UInt16, 0 | ``UInt32, 0 => return .con "int" []
  | ``UInt64, 0 => return .con "int64" []
  | ``USize, 0 => return .con "nativeint" []
  | ``Float, 0 => return .con "float" []
  | ``Float32, 0 => return .con "float32" []
  | ``Bool, 0 | ``Decidable, 1 => return .con "bool" []
  | ``PUnit, 0 => return .con "unit" []
  | ``Array, 1 => return .con "Lean_types.Array.t" [← arg 0]
  | ``Thunk, 1 => return .con "Lean_types.Thunk.t" [← arg 0]
  | ``Task, 1 => return .con "Lean_types.Task.t" [← arg 0]
  | ``List, 1 => return .con "list" [← arg 0]
  | ``Option, 1 => return .con "option" [← arg 0]
  | ``Prod, 2 => return .tuple [← arg 0, ← arg 1]
  -- The results of [EST] (and hence [IO]) actions.
  | ``EST.Out, 3 => return .con "result" [← arg 2, ← arg 0]
  | _, _ =>
  if isRuntimeBuiltinType c then return .obj
  let some (.inductInfo info) := (← getEnv).find? c | return .obj
  if info.numIndices != 0 || args.size != info.numParams || info.isUnsafe then
    return .obj
  let ctx ← read
  let inModule := (← getEnv).getModuleIdxFor? c == some ctx.modIdx
  let apply (entry : TypeEntry) : TyM Ty := do
    let mut tys := #[]
    for i in [0:args.size] do
      if entry.vars[i]!.isSome then tys := tys.push (← arg i)
    return .con entry.name tys.toList
  match ← trivialStructure? c with
  | none => return .obj
  | some (some trivial) =>
    if ctx.depth > 32 then return .obj
    if !inModule || ctx.expand then return ← trivialTy trivial us args
    if let some entry := (← get).types[c]? then
      let some entry := entry | return .obj
      return ← apply entry
    let entry ← registerType c info
    let body ← Meta.forallBoundedTelescope info.type (some info.numParams)
        fun ps _ => do
      let vars := (ps.zip entry.vars).toList.filterMap fun (p, v) =>
        v.map (p.fvarId!, ·)
      withReader (fun c => { c with vars, expand := true })
        (trivialTy trivial (info.levelParams.map mkLevelParam) ps)
    let decl := s!"type {typeParams entry.vars}{entry.name} = {body.print 0}"
    modify fun s => { s with aliases := s.aliases.push decl }
    apply entry
  | some none =>
    if let some entry := (← get).types[c]? then
      let some entry := entry | return .obj
      return ← apply entry
    if !inModule then
      if let some (idx, unit) ← foreignUnit? c then
        loadForeignTypes idx unit
        if let some entry := (← get).foreign[c]? then return ← apply entry
    let abstract := hasComputedFields (← getEnv) c
    if !inModule || !(abstract || (← hasSimpleLayout info)) then
      modify fun s => { s with types := s.types.insert c none }
      return .obj
    let entry ← registerType c info
    let decl ← dataDecl info entry
    modify fun s => { s with datas := s.datas.push decl }
    apply entry

/-- The type of the only relevant field of a trivial structure. -/
partial def trivialTy (trivial : TrivialStructureInfo) (us : List Level)
    (args : Array Expr) : TyM Ty := do
  let some (.ctorInfo ctor) := (← getEnv).find? trivial.ctorName | return .obj
  if us.length != ctor.levelParams.length then return .obj
  let type := ctor.type.instantiateLevelParams ctor.levelParams us
  let type ← Meta.instantiateForall type args[*...trivial.numParams]
  Meta.forallBoundedTelescope type (some ctor.numFields) fun fields _ => do
    let some field := fields[trivial.fieldIdx]? | return .obj
    withReader (fun c => { c with bind := false, depth := c.depth + 1 })
      (toTy (← Meta.inferType field))

/-- The fields of the blocks of a constructor, in order: the pointers, then the
word-sized scalars, then the other scalars in order of offset (see
[make_block] in lcnf_to_flambda.ml). -/
partial def ctorFields (ctor : ConstructorVal) (entry : TypeEntry) :
    TyM (Array Ty) := do
  let layout ← getCtorLayout ctor.name
  let arity := ctor.numParams + ctor.numFields
  Meta.forallBoundedTelescope ctor.type (some arity) fun xs _ => do
    let vars := (xs.zip entry.vars).toList.filterMap fun (p, v) =>
      v.map (p.fvarId!, ·)
    let mut objects := #[]
    let mut usizes := #[]
    let mut scalars := #[]
    for i in [0:ctor.numFields] do
      let some x := xs[ctor.numParams + i]? | continue
      let ty ←
        withReader (fun c => { c with vars, bind := false, expand := true })
          (toTy (← Meta.inferType x))
      let ty := if ty.isErased then .obj else ty
      match layout.fieldInfo[i]? with
      | some (.object index _) => objects := objects.push (index, ty)
      | some (.usize index) =>
        usizes := usizes.push (index, .con "nativeint_u" [])
      | some (.scalar _ offset type) =>
        scalars := scalars.push (offset, scalarTy type)
      | _ => pure ()
    let sorted (fields : Array (Nat × Ty)) :=
      fields.qsort (·.1 < ·.1) |>.map (·.2)
    return sorted objects ++ sorted usizes ++ sorted scalars

/-- The right-hand side of the declaration of a variant or record type. -/
partial def dataBody (info : InductiveVal) (entry : TypeEntry) :
    TyM String := do
  let env ← getEnv
  let mut ctors := #[]
  for c in info.ctors do
    let some (.ctorInfo ctor) := env.find? c | continue
    ctors := ctors.push (ctor, ← ctorFields ctor entry)
  let isFloat (ty : Ty) := ty.print 0 == "float#"
  match ctors with
  | #[] => return " |"
  | #[(ctor, tys)] =>
    -- OxCaml would store a record of floats differently.
    if isStructure env info.name && !tys.isEmpty && !tys.all isFloat then
      let layout ← getCtorLayout ctor.name
      let names := getStructureFields env info.name
      let mut fields := #[]
      for h : i in [0:layout.fieldInfo.size] do
        let key ← match layout.fieldInfo[i] with
          | .object index _ => pure index
          | .usize index => pure index
          | .scalar _ offset _ =>
            pure (layout.ctorInfo.size + layout.ctorInfo.usize + offset)
          | _ => continue
        fields := fields.push (key, names[i]?.getD (.mkSimple s!"field{i}"))
      let mut out := " {"
      let mut used : Array String := #[]
      for (_, field) in fields.qsort (·.1 < ·.1), ty in tys do
        let name := fresh used.contains (lowerIdent keywords field)
        used := used.push name
        out := out ++ s!"\n  {name} : {ty.print 0};"
      return out ++ "\n}"
  | _ => pure ()
  let mut out := ""
  for (ctor, tys) in ctors do
    let name ← ctorName entry.name ctor.name
    out := out ++ s!"\n  | {name}"
    if !tys.isEmpty then
      out := out ++ " of " ++ " * ".intercalate (tys.toList.map (·.print 2))
  return out

/-- The declaration of a variant or record type, without [type] or [and]. A
type with computed fields is declared abstract, since OxCaml code can only
pass its values around. -/
partial def dataDecl (info : InductiveVal) (entry : TypeEntry) :
    TyM String := do
  let lhs := s!"{typeParams entry.vars}{entry.name}"
  if hasComputedFields (← getEnv) info.name then return lhs
  return s!"{lhs} ={← dataBody info entry}"

end

/-- Makes the type of a declaration agree with its parameters in LCNF, which
are the arguments that its closure takes. -/
def fixParams (ty : Ty) (ps : List (Param .impure)) : Option Ty :=
  match ps, ty with
  | [], ty => some ty
  | p :: ps, .arrow dom cod =>
    let dom :=
      if p.type.isErased then .erased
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
declaration generated by Lean, and is not marked [unsafe]. The type of an
unsafe declaration does not constrain what its value can do (see
[unsafeCast]). -/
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
or because it is a constant computed by an [initialize] action. -/
def hasValue (n : Name) : CoreM Bool := do
  let some d ← getMonoDecl? n | return false
  if d.value matches .code _ then return true
  return d.params.isEmpty && (← initFn? n).isSome

/-- The declaration compiled in place of one marked [implemented_by], if the
interface can present it under the name of the latter. This requires the
implementation to belong to the same module and to have a value in the unit
(see [hasValue]). The interface must also have no value for the
implementation under its own name, as it always has for [main] (see
[selectRoots]). -/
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
  [decl] or the declaration that [decl] implements. -/
  name : Name
  /-- The translation of the Lean type of [name]. -/
  ty : Ty

/-- A name for use in a comment of the interface. OxCaml lexes string literals
in comments, both quoted ([{id|...|id}]) and ordinary ones, and ends a comment
at [*)]. The characters that could start a string literal or end a comment
are therefore replaced. -/
def mliComment (n : Name) : String :=
  let s := n.toString (escape := false)
  String.ofList (s.toList.map fun c =>
    if c == '"' || c == '*' || c == '{' then '?' else c)

/-- The parameter types and the result type of a function type. -/
def Ty.spine : Ty → List Ty
  | .arrow a b => a :: b.spine
  | ty => [ty]

def valDecl (name : String) (ty : Ty) : String :=
  let line := s!"val {name} : {ty.print 0}"
  if line.length ≤ 80 then line
  else s!"val {name} :\n  " ++ " ->\n  ".intercalate (ty.spine.map (·.print 1))

/-- The names of the values of an interface, in order. The declaration [main]
is always named [main], even if another declaration, such as [Main], would
otherwise have had that name. A program runs [main] under that name, and
OxCaml code can also call it under that name. -/
def valNames (vals : Array (Name × Ty)) : Array String := Id.run do
  let mut used : Std.HashSet String := {}
  if vals.any (·.1 == `main) then used := used.insert "main"
  let mut names := #[]
  for (n, _) in vals do
    let name :=
      if n == `main then "main" else fresh used.contains (lowerIdent keywords n)
    used := used.insert name
    names := names.push name
  return names

/-- How a program runs the value for the declaration [main] in an interface,
as determined by its type there. The result is [args] if the value takes the
command line and [no-args] otherwise, followed by [exit-code] if it returns
the exit status of the program and [no-exit-code] if it returns nothing. Lean
only accepts a [main] of one of these four types. -/
def entryPoint (ty : Ty) : String :=
  let spine := ty.spine
  let args := if spine.length > 2 then "args" else "no-args"
  let exitCode :=
    match spine.getLast? with
    | some (.con "result" [.con "int" [], _]) => "exit-code"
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
  for d in state.aliases do h.putStrLn s!"\n{d}"
  for (n, ty) in vals, name in valNames vals do
    h.putStrLn s!"\n(* {mliComment n} *)\n{valDecl name ty}"
  h.flush

/-- The declarations of a module for which its interface has values, with the
translations of their Lean types. These are the user's declarations that have
values, except for instances whose types cannot be described, together with
[main]. Since a program runs [main], it is included even if it is [unsafe] or
has no source range (for example because a metaprogram generated it). For a
declaration marked [implemented_by], the value is that of its implementation.
The types selected by [declaredTypes] are declared under the names given by
[declaredTypeNames], so that the interfaces of other units can refer to
them. -/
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
  let declare : TyM Unit := do
    let declared ← declaredTypeNames modIdx
    let entries ← declared.mapM fun (n, info, name) => registerType n info name
    for (_, info, _) in declared, entry in entries do
      let decl ← dataDecl info entry
      modify fun s => { s with datas := s.datas.push decl }
  let ((), mliState') ← (declare.run { modIdx } |>.run mliState).run'
  mliState := mliState'
  for (n, decl) in candidates do
    if implementations.contains decl then continue
    let some info := env.find? n | continue
    let act := (toTy info.type).run { modIdx, bind := true } |>.run mliState
    let (ty, mliState') ← act.run'
    if ty.isErased || (Meta.isInstanceCore env n && ty.hasObj) then continue
    mliState := mliState'
    if decl != n then implementations := implementations.insert decl
    roots := roots.push { decl, name := n, ty }
  return (roots, mliState)

end LcnfInterface
