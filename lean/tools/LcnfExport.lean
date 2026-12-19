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

import LcnfInterface
import Lean

/-!
Dumps the code of a Lean module, and of everything it depends on, as
s-expressions that `ocamlopt` translates into Flambda 2.

The code is taken from the end of the mono phase of the Lean compiler, which
is after lambda lifting. The closed terms that Lean's `extractClosed` pass
moved out of the declarations are moved out of that code again, and the code
is then put through Lean's own `toImpure` and `explicitBoxing` passes. Lean
therefore decides which closed terms are computed once, as well as
constructor layouts and boxing. The closed terms of `main` are the
exception: they stay in `main` (see `lower`). No reference counting has been
inserted at that point.

A floating-point number that Lean's library computes from literals is
computed here, by that library, and written out as a literal.

The file ends with a table of the inductive types whose constructors the code
mentions. The table lists the constructors of each type in Lean's order, with
Lean's layouts. The code refers to constructors by name, and the translator
decides how they are numbered at run time.

An OxCaml interface for the module is written alongside (see
LcnfInterface.lean). It has one value for each declaration marked `root`, in
the order in which these declarations appear in the output. A second file
describes how a program runs the module's `main` (see `entryPoint` in
LcnfInterface.lean), or records that the module has none.

Usage: lean --run LcnfExport.lean MODULE OUTPUT.lcnf
       lean --run LcnfExport.lean --closure DIR [--imports] MODULE...
       lean --run LcnfExport.lean --only OUTPUT.lcnf --library DIR
         [--known DIR]... MODULE

LEAN_PATH must contain the directories of MODULE.olean and
LcnfInterface.olean. The first form also writes OUTPUT.mli and OUTPUT.main.
The second form writes UNIT.lcnf, UNIT.mli, UNIT.main and UNIT.deps for each
module needed, and DIR/ORDER. With --imports, the modules needed include all
those that the named modules import at run time (not with meta import),
directly or indirectly. The third form writes OUTPUT.mli, OUTPUT.main and
OUTPUT.deps for MODULE only. It fails unless every module that MODULE needs
has its UNIT.deps in the library or in one of the known directories.
-/

open Lean Compiler LCNF
open LcnfInterface

namespace LcnfExport

def quoteBytes (bytes : ByteArray) : String := Id.run do
  let mut out := "\""
  for b in bytes.data do
    if b == 34 then out := out ++ "\\\""
    else if b == 92 then out := out ++ "\\\\"
    else if b >= 32 && b < 127 then out := out.push (Char.ofNat b.toNat)
    else
      out := (out ++ "\\x").push (Nat.digitChar (b.toNat / 16))
        |>.push (Nat.digitChar (b.toNat % 16))
  return out ++ "\""

def quote (s : String) : String := quoteBytes s.toUTF8

/-- A string component of a name. A dot or a backslash is preceded by a
backslash, and `\#` is prepended if the component consists only of digits. -/
def nameComponent (s : String) : String :=
  let escaped := s.foldl (init := "") fun out c =>
    if c == '.' || c == '\\' then (out.push '\\').push c else out.push c
  if !s.isEmpty && s.all Char.isDigit then "\\#" ++ escaped else escaped

/-- A name as text, such that different names give different texts. The
components are separated by dots, and numeric components are written in
decimal. Most names are printed as Lean prints them. -/
def nameText : Name → String
  | .anonymous => "\\@"
  | .str .anonymous s => nameComponent s
  | .str p s => nameText p ++ "." ++ nameComponent s
  | .num .anonymous n => toString n
  | .num p n => nameText p ++ "." ++ toString n

/-- The S-expressions of an `.lcnf` file, with the line breaks of the
file. -/
inductive Sexp where
  /-- Written as it is: a keyword or a number. -/
  | atom (text : String)
  /-- Written between double quotes (see `quoteBytes`). -/
  | str (s : String)
  | bytes (b : ByteArray)
  /-- `(x y z)`. -/
  | list (items : Array Sexp)
  /-- `(xyz)`, for a list of lists. -/
  | packed (items : Array Sexp)
  /-- The items of `head` as in a list, then each item of `body` on a line of
  its own: `(x y\nz\nt)`. -/
  | block (head body : Array Sexp)
  deriving Inhabited

/-- `acc` followed by the text of an S-expression. The text is built by
appending to one string. Joining strings at each level of nesting would copy
the text of a continuation once for every binding before it. -/
partial def Sexp.renderTo (acc : String) : Sexp → String
  | .atom text => acc ++ text
  | .str s => acc ++ quote s
  | .bytes b => acc ++ quoteBytes b
  | .list items => (renderItems " " (acc.push '(') items).push ')'
  | .packed items => (renderItems "" (acc.push '(') items).push ')'
  | .block head body =>
    let acc := renderItems " " (acc.push '(') head
    (body.foldl (fun acc x => x.renderTo (acc.push '\n')) acc).push ')'
where
  renderItems (sep acc : String) (items : Array Sexp) : String :=
    (items.foldl (init := (acc, true)) fun (acc, first) x =>
      (x.renderTo (if first then acc else acc ++ sep), false)).1

/-- The text of an S-expression, followed by a line break. -/
def Sexp.render (x : Sexp) : String := (x.renderTo "").push '\n'

/-- The list of the atom `head` followed by `items`. -/
def Sexp.form (head : String) (items : Array Sexp := #[]) : Sexp :=
  .list (#[.atom head] ++ items)

def Sexp.num [ToString α] (n : α) : Sexp := .atom (toString n)

/-- The name of a declaration, a constructor or a type. -/
def Sexp.name (n : Name) : Sexp := .str (nameText n)

/-- A human-readable name, used as a hint and not as an identifier. -/
def Sexp.hint (n : Name) : Sexp := .str (n.toString (escape := false))

def Sexp.type (e : Expr) : Sexp :=
  match e with
  | .const n _ => .name n
  | _ => .str (toString e)

/-- The version of the format of `.lcnf` files, which the reader checks
(`format_version` in lean/lcnf/lcnf.ml). -/
def formatVersion : Nat := 8

/-- A value that is known at export time: a literal, or the result of a
function of Lean's library applied to known values. -/
inductive Known where
  | nat (n : Nat)
  | int (i : Int)
  | bool (b : Bool)
  | uint32 (n : UInt32)
  | uint64 (n : UInt64)
  | float (x : Float)
  | float32 (x : Float32)

/-- The value of a mono value whose arguments are all known, for the
functions that construct floating-point numbers from literals. The value is
computed by calling the function itself, so the result is bit-for-bit
identical to that of the compiled call. `known` contains the variables in
scope whose values are known, and `consts` the closed terms whose values are
known. -/
def knownValue (known : Std.HashMap FVarId Known) (consts : NameMap Known) :
    LetValue .pure → Option Known
  | .lit (.nat n) => some (.nat n)
  | .lit (.uint32 n) => some (.uint32 n)
  | .lit (.uint64 n) => some (.uint64 n)
  | .const f _ args _ => do
    let args ← args.mapM fun (a : Arg .pure) =>
      match a with
      | .fvar x => known[x]?
      | _ => none
    match f, args with
    | ``Bool.true, #[] => some (.bool true)
    | ``Bool.false, #[] => some (.bool false)
    | ``Int.ofNat, #[.nat n] => some (.int (Int.ofNat n))
    | ``Int.negSucc, #[.nat n] => some (.int (Int.negSucc n))
    | ``Int.neg, #[.int i] => some (.int (-i))
    | ``Float.ofScientific, #[.nat m, .bool s, .nat e] =>
      some (.float (Float.ofScientific m s e))
    | ``Float.ofNat, #[.nat n] => some (.float (Float.ofNat n))
    | ``Float.ofInt, #[.int i] => some (.float (Float.ofInt i))
    | ``Float.neg, #[.float x] => some (.float (Float.neg x))
    | ``Float.ofBits, #[.uint64 n] => some (.float (Float.ofBits n))
    | ``Float.toFloat32, #[.float x] => some (.float32 x.toFloat32)
    | ``Float32.ofScientific, #[.nat m, .bool s, .nat e] =>
      some (.float32 (Float32.ofScientific m s e))
    | ``Float32.ofNat, #[.nat n] => some (.float32 (Float32.ofNat n))
    | ``Float32.ofInt, #[.int i] => some (.float32 (Float32.ofInt i))
    | ``Float32.neg, #[.float32 x] => some (.float32 (Float32.neg x))
    | ``Float32.ofBits, #[.uint32 n] => some (.float32 (Float32.ofBits n))
    | ``Float32.toFloat, #[.float32 x] => some (.float x.toFloat)
    | f, #[] => consts.find? f
    | _, _ => none
  | _ => none

/-- A known floating-point number as a literal of the given type of the
lowered code. The literal specifies the bits of the number. There is no
literal for a NaN, whose bits Lean does not specify. -/
def Known.literal? (type : Expr) : Known → Option Sexp
  | .float x =>
    if type == ImpureType.float && !x.isNaN then
      some (.form "f64" #[.num x.toBits])
    else none
  | .float32 x =>
    if type == ImpureType.float32 && !x.isNaN then
      some (.form "f32" #[.num x.toBits])
    else none
  | _ => none

structure State where
  fvars : Std.HashMap FVarId Nat := {}
  /-- The variables bound to known values, recorded from the mono code. -/
  known : Std.HashMap FVarId Known := {}
  /-- The closed terms, among those moved out of the declarations printed so
  far, whose values are known. -/
  knownConsts : NameMap Known := {}
  /-- The types matched on, indexed by scrutinee, recorded from the mono
  code. -/
  casesTypes : Std.HashMap FVarId Name := {}
  /-- The types of the arguments of `getObjTagNat`, indexed by the variable
  bound to the result, recorded from the mono code. -/
  ctorIdxTypes : Std.HashMap FVarId Name := {}
  /-- The inductive types mentioned by the code printed so far. -/
  inductives : NameSet := {}

abbrev M := StateRefT State CoreM

/-- The data computed once for all the modules exported by one run. -/
structure Shared where
  /-- See `initImports`. -/
  initImports : Std.HashMap Nat (Array ModuleIdx) := {}
  /-- The Lean declarations marked `@[export name]`, indexed by that name. The
  entry is `none` for a name under which more than one declaration is
  exported. Computed when first needed. -/
  exported : Option (Std.HashMap String (Option Name)) := none

abbrev ExportM := StateRefT Shared CoreM

def fv (x : FVarId) : M Sexp := do
  match (← get).fvars[x]? with
  | some n => return .num n
  | none =>
    let n := (← get).fvars.size
    modify fun s => { s with fvars := s.fvars.insert x n }
    return .num n

def binder (x : FVarId) (name : Name) (type : Expr) : M (Array Sexp) :=
  return #[← fv x, .hint name, .type type]

def arg : Arg .impure → M Sexp
  | .fvar x => fv x
  | _ => pure (.atom "erased")

def args (xs : Array (Arg .impure)) : M (Array Sexp) := xs.mapM arg

def mention (typeName : Name) : M Unit :=
  modify fun s => { s with inductives := s.inductives.insert typeName }

/-- The inductive type of a constructor. The objects that hold the fields
that do not fit into a constructor object carry the name of a nonexistent
constructor. -/
def ctorType? (ctorName : Name) : CoreM (Option Name) := do
  let some (.ctorInfo info) := (← getEnv).find? ctorName | return none
  return some info.induct

def ctorRef (i : CtorInfo) : M Sexp := do
  if let some typeName ← ctorType? i.name then mention typeName
  return .name i.name

/-- The entry of an inductive type in the table, which lists its constructors
in Lean's order. Each constructor comes with its index, the sizes of its
object (pointer fields, word-sized scalars and bytes of other scalars), and
the byte offsets and types of those other scalars. Fails if Lean cannot
provide the layout of a constructor, or if OxCaml cannot represent its
objects (see `isTooWide`), since the code builds or matches on its values. -/
def inductiveDecl (typeName : Name) : CoreM (Option Sexp) := do
  let some (.inductInfo info) := (← getEnv).find? typeName | return none
  let mut ctors := #[]
  for c in info.ctors do
    let ⟨i, fields⟩ ← try getCtorLayout c catch e =>
      throwError "no layout for the constructor {c} of the type {typeName}, \
        which the code uses: {e.toMessageData}"
    if isTooWide i then
      throwError "the constructor {c} of the type {typeName} has scalar \
        fields and more than {maxMixedObjects} object fields; at most \
        {maxMixedObjects} object fields are supported beside scalar fields"
    let mut scalars := #[]
    for f in fields do
      if let .scalar _ offset type := f then
        scalars := scalars.push (.list #[.num offset, .type type])
    ctors := ctors.push <| .form "ctor"
      #[.name i.name, .num i.cidx, .num i.size, .num i.usize, .num i.ssize,
        .form "scalars" scalars]
  return some (.block #[.atom "inductive", .name typeName] ctors)

def lit : LitValue → Sexp
  | .nat n => .form "nat" #[.str (toString n)]
  | .str s => .form "str" #[.str s]
  | .uint8 n => .form "u8" #[.num n]
  | .uint16 n => .form "u16" #[.num n]
  | .uint32 n => .form "u32" #[.num n]
  | .uint64 n => .form "u64" #[.num n]
  | .usize n => .form "usize" #[.num n]
  | .byteArray bytes => .form "bytes" #[.bytes bytes]

/-- Fails on an operation that cannot occur in the lowered code. Lean's passes
up to `explicitBoxing` generate no such operation, as they insert no
reference counting and reuse no memory. -/
def unexpected (operation : String) : M α :=
  throwError "unexpected {operation} in the code after explicitBoxing"

def value : LetValue .impure → M Sexp
  | .lit v => pure (lit v)
  | .erased => pure (.form "erased")
  | .fvar f xs => do
    let f ← fv f
    return .form "ap" (#[f] ++ (← args xs))
  | .ctor i xs _ => do
    match ← ctorType? i.name with
    | some typeName =>
      mention typeName
      return .form "mk" (#[.name i.name] ++ (← args xs))
    | none => return .form "object" (#[.num i.cidx] ++ (← args xs))
  | .oproj i x _ => return .form "oproj" #[.num i, ← fv x]
  | .uproj i x _ => return .form "uproj" #[.num i, ← fv x]
  | .sproj n off x _ => return .form "sproj" #[.num n, .num off, ← fv x]
  | .fap f xs _ => return .form "fap" (#[.name f] ++ (← args xs))
  | .pap f xs _ => return .form "pap" (#[.name f] ++ (← args xs))
  | .box ty x _ => return .form "box" #[.type ty, ← fv x]
  | .unbox x _ => return .form "unbox" #[← fv x]
  | .reset .. => unexpected "reset"
  | .reuse .. => unexpected "reuse"
  | .isShared .. => unexpected "isShared"
  | .proj .. => unexpected "projection of a structure"
  | .const .. => unexpected "reference to a constant (not a call)"

/-- The parameters of a function or a join point, with their types mapped by
`type`. -/
def params (ps : Array (Param .impure)) (type : Expr → Expr := id) : M Sexp :=
  return .packed (← ps.mapM fun p =>
    return .list (← binder p.fvarId p.binderName (type p.type)))

/-- Variables are numbered in the order in which this function encounters
them, which is not always the order in which they are printed. -/
partial def code : Code .impure → M Sexp
  | .let d k => do
    let v ← value d.value
    -- A call that computes the constructor index of its argument is marked
    -- as such.
    let v ←
      match (← get).ctorIdxTypes[d.fvarId]?, d.value with
      | some typeName, .fap _ #[_, .fvar x] _ =>
        if typeName == ``lcAny then
          throwError "cannot compile a constructor index ([T.ctorIdx], which \
            derived instances also use): Lean's compiled code has lost the \
            type of the value (lcAny), and the exporter cannot recover it \
            from the surrounding code, for example when a type parameter of \
            the function that returned the value is determined only by an \
            instance argument. Compute the index in a @[noinline] function \
            whose parameter has the inductive type, and call that."
        mention typeName
        pure (.form "ctoridx" #[.name typeName, ← fv x, v])
      | _, _ => pure v
    -- A known floating-point number is printed as a literal.
    let v :=
      ((← get).known[d.fvarId]?.bind (Known.literal? d.type)).getD v
    let bound ← binder d.fvarId d.binderName d.type
    return .block (#[.atom "let"] ++ bound ++ #[v]) #[← code k]
  | .jp d k => do
    let ps ← params d.params
    let j ← fv d.fvarId
    let body ← code d.value
    return .block #[.atom "jp", j, ps] #[body, ← code k]
  | .jmp j xs => do
    let j ← fv j
    return .form "jmp" (#[j] ++ (← args xs))
  | .cases c => do
    -- The type matched on is that of the constructor of any alternative, or
    -- failing that the type recorded for the variable from the mono code.
    let fromAlts ← c.alts.findSomeM? fun a => do
      match a with
      | .ctorAlt i _ _ => ctorType? i.name
      | _ => return none
    let type ←
      match fromAlts <|> (← get).casesTypes[c.discr]? with
      | some typeName =>
        mention typeName
        pure #[.name typeName]
      | none => pure #[]
    let mut alts := #[]
    for a in c.alts do
      match a with
      | .ctorAlt i k _ =>
        let ctor ← ctorRef i
        alts := alts.push (.form "alt" #[ctor, ← code k])
      | .default k => alts := alts.push (.form "default" #[← code k])
    let discr ← fv c.discr
    return .block (#[.atom "cases", discr] ++ type) alts
  | .return x => return .form "ret" #[← fv x]
  | .unreach _ => return .form "unreach"
  | .uset x i y k _ => do
    let x ← fv x
    let y ← fv y
    return .block #[.atom "uset", x, .num i, y] #[← code k]
  | .sset x n off y ty k _ => do
    let x ← fv x
    let y ← fv y
    return .block #[.atom "sset", x, .num n, .num off, y, .type ty]
      #[← code k]
  | .oset .. => unexpected "oset"
  | .setTag .. => unexpected "setTag"
  | .inc .. => unexpected "inc"
  | .dec .. => unexpected "dec"
  | .del .. => unexpected "del"
  | .fun .. => unexpected "local function"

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

partial def deps (c : Code .impure) (acc : Array Name) : Array Name :=
  match c with
  | .let d k =>
    let acc :=
      match d.value with
      | .fap f _ _ | .pap f _ _ => acc.push f
      | _ => acc
    deps k acc
  | .jp d k => deps k (deps d.value acc)
  | .cases cs =>
    cs.alts.foldl (init := acc) fun acc a =>
      match a with
      | .ctorAlt _ k _ | .default k => deps k acc
  | .uset _ _ _ k _ | .sset _ _ _ _ _ k _ => deps k acc
  | _ => acc

def externName (d : ExternAttrData) : Sexp :=
  match getExternEntryFor d `c with
  | some (.standard _ fn) => .form "extern" #[.str fn]
  | some (.inline _ pat) => .form "extern-inline" #[.str pat]
  | _ => .form "extern-opaque"

/-- The source file of a module, relative to the root of its package. -/
def moduleFile (modName : Name) : String :=
  let parts := modName.components.map (·.toString (escape := false))
  "/".intercalate parts ++ ".lean"

/-- A name without its last component. The compiler adds suffixes to hygienic
names before their macro scopes. -/
def parentName (n : Name) : Name :=
  if n.hasMacroScopes then
    let view := extractMacroScopes n
    if view.name.isAnonymous then .anonymous
    else { view with name := view.name.getPrefix }.review
  else n.getPrefix

/-- The position at which an initialiser is declared in its module. For an
initialiser declared directly, this is the line and column of its
declaration, followed by 0. For one that the compiler derived from a
declaration (such as the action registering the documentation of a
`builtin_initialize`), it is the position of that declaration, followed by
1. -/
partial def initPosition (n : Name) (derived : Nat := 0) :
    CoreM (Nat × Nat × Nat) := do
  if n.isAnonymous then return (0, 0, derived)
  let ranges? ← match ← findDeclarationRanges? n with
    | some ranges => pure (some ranges)
    | none => findDeclarationRanges? (privateToUserName n)
  match ranges? with
  | some ranges =>
    return (ranges.range.pos.line, ranges.range.pos.column, derived)
  | none => initPosition (parentName n) 1

/-- Whether a module has declarations made with `initialize` or
`builtin_initialize`. -/
def hasInitialisers (env : Environment) (modIdx : ModuleIdx) : Bool :=
  !(builtinInitAttr.ext.getModuleEntries env modIdx).isEmpty
    || !(regularInitAttr.ext.getModuleEntries env modIdx).isEmpty

/-- The last macro scope of a name, or 0. Macro scopes are numbered in the
order in which a module is elaborated, and `initialize` gives one to the
action that it declares. -/
def lastMacroScope (n : Name) : Nat :=
  if n.hasMacroScopes then (extractMacroScopes n).scopes.foldl max 0 else 0

/-- The declarations made by `initialize` and `builtin_initialize` in a
module, in the order in which Lean runs them, which is the order of
declaration. These are constants, and actions run only for their effects
(marked `true`). An action (with no constant) marked `meta` is omitted. Lean
runs such an action when compiling the modules that import this one, but the
program that Lean builds from a module under `module` does not run it, as for
a module imported with `meta import` (see `initImports`). A constant declared
by a `meta` `initialize` is kept, since code of the unit may use it. A
program compiled by OxCaml computes it, whereas native Lean does not (this
difference is listed in the documentation).

Lean records the declarations of each of the two kinds in order, and that
order is used here. Source positions would not be sufficient, since several
declarations can come from one line or from one use of a macro. Positions are
only used to interleave the two kinds when a module has both. At a single
position, the macro scopes of the actions are compared, since one use of a
macro can declare both kinds. -/
def initialisers (modIdx : ModuleIdx) : CoreM (Array (Name × Bool)) := do
  let env ← getEnv
  let entries (attr : ParametricAttribute Name) :=
    (attr.ext.getModuleEntries env modIdx).filter fun (n, f) =>
      !(f.isAnonymous && isMarkedMeta env n)
  let builtin := entries builtinInitAttr
  let regular := (entries regularInitAttr).filter fun (n, _) =>
    !builtin.any (·.1 == n)
  let kinds (ns : Array (Name × Name)) :=
    ns.map fun (n, f) => (n, f.isAnonymous)
  if builtin.isEmpty then return kinds regular
  if regular.isEmpty then return kinds builtin
  let position (ns : Array (Name × Name)) :=
    ns.mapM fun (n, f) => do
      let (line, column, derived) ← initPosition n
      return [line, column, derived,
        lastMacroScope (if f.isAnonymous then n else f)]
  let builtinAt ← position builtin
  let regularAt ← position regular
  let rec before : List Nat → List Nat → Bool
    | a :: as, b :: bs => a < b || (a == b && before as bs)
    | _, _ => false
  let mut out := #[]
  let mut i := 0
  let mut j := 0
  while i < builtin.size || j < regular.size do
    if i < builtin.size
        && (j == regular.size || !before regularAt[j]! builtinAt[i]!) then
      out := out.push builtin[i]!
      i := i + 1
    else
      out := out.push regular[j]!
      j := j + 1
  return kinds out

/-- The modules with initialisers imported by a module, in the order of the
imports, which is the order in which Lean initialises them. An imported module
without initialisers is replaced by the result of this function for it.
Every module whose initialisers Lean runs before those of `modIdx` is
therefore either listed or reachable from a listed module.

A module imported with `meta import` is omitted. The program that Lean builds
from a module (under `module`) initialises such a module only if it is also
imported at run time. (Lean also initialises it when the program's own module
is not under `module`, but a unit cannot depend on that.) -/
partial def initImports (modIdx : ModuleIdx) : ExportM (Array ModuleIdx) := do
  if let some found := (← get).initImports[modIdx.toNat]? then return found
  let env ← getEnv
  let mut out : Array ModuleIdx := #[]
  for i in (env.header.moduleData[modIdx.toNat]?.map (·.imports)).getD #[] do
    if i.isMeta then continue
    let some idx := env.getModuleIdx? i.module | continue
    let found ←
      if hasInitialisers env idx then pure #[idx] else initImports idx
    for idx in found do
      if !out.contains idx then out := out.push idx
  modify fun s =>
    { s with initImports := s.initImports.insert modIdx.toNat out }
  return out

/-- The source range of a declaration as `(loc FILE LINE COL END_LINE END_COL)`
(lines from 1, columns from 0), or `(noloc)`. A declaration generated by the
compiler, such as `f._lam_0`, `f._boxed` or `f._at_.g.spec_0`, is given the
range of the declaration from which it was derived, which is the longest
prefix of its name that has a range. -/
partial def declLoc (n : Name) : CoreM Sexp := do
  match ← declRange? n with
  | some (file, r) =>
    return .form "loc" #[.str file, .num r.pos.line, .num r.pos.column,
      .num r.endPos.line, .num r.endPos.column]
  | none => return .form "noloc"
where
  declRange? (n : Name) : CoreM (Option (String × DeclarationRange)) := do
    if n.isAnonymous then return none
    let some ranges ← findDeclarationRanges? n | declRange? (parentName n)
    let env ← getEnv
    let file := match env.getModuleIdxFor? n with
      | some idx => (env.header.moduleNames[idx]?.map moduleFile).getD ""
      | none => ""
    if file.isEmpty then return none
    return some (file, ranges.range)

/-- The declaration for which Lean's compiler specialised a declaration, if
it is a specialisation. Lean names `f._at_.g.spec_N` the version of `f` that
it specialises for the code of `g`, and `g` may itself be a specialisation. -/
def specialisedFor? : Name → Option Name
  | .str p s =>
    if s == "_at_" then some .anonymous
    else (specialisedFor? p).map (.str · s)
  | .num p i => (specialisedFor? p).map (.num · i)
  | .anonymous => none

/-- Runs `act`, which exports the declaration `n` of the module `modName` or a
declaration derived from it. The errors thrown by `act` are annotated with
the name of `n` and the place where it is declared. For a specialisation,
that place is the declaration for which it was specialised (see
`specialisedFor?`), since the cause of an error lies in the code that the
user can change. -/
def inDecl (modName n : Name) (act : CoreM α) : CoreM α := do
  try act catch e =>
    let source := (specialisedFor? n).getD n
    let place ← match ← declLoc.declRange? source with
      | some (file, r) => pure s!"{file}:{r.pos.line}:{r.pos.column}: "
      | none => pure ""
    throwError "{place}module {modName}, declaration {n}: {e.toMessageData}"

def inlineAttrStr : Option InlineAttributeKind → String
  | none => "default"
  | some .inline => "inline"
  | some .noinline => "noinline"
  | some .macroInline => "macro_inline"
  | some .inlineIfReduce => "inline_if_reduce"
  | some .alwaysInline => "always_inline"

/-- The functions that the OxCaml runtime (`Lean_runtime`) defines under a
name under which a declaration of Lean's libraries is exported
(`@[export name]`). For these names, the runtime's function is used instead
of the Lean declaration. If a name is missing here, the only consequence is
that the Lean declaration is used. `check_runtime_exports` in
tests/lcnf/run_driver_checks.sh checks that the list contains exactly these
names. -/
def runtimeExports : List String :=
  ["lean_decode_decimal_lit", "lean_int_trailing_zeros",
   "lean_nat_big_to_decimal",
   "lean_nat_gcd", "lean_nat_log2", "lean_nat_pow", "lean_nat_powmod",
   "lean_nat_trailing_zeros", "lean_string_any", "lean_string_capitalize",
   "lean_string_contains", "lean_string_drop", "lean_string_dropright",
   "lean_string_foldl",
   "lean_string_front", "lean_string_intercalate", "lean_string_isempty",
   "lean_string_isprefixof", "lean_string_nextwhile", "lean_string_offsetofpos",
   "lean_string_pos_min", "lean_string_pos_sub", "lean_string_posof",
   "lean_string_pushn",
   "lean_string_slice_to_nat", "lean_string_trim", "lean_substring_all",
   "lean_substring_beq", "lean_substring_drop", "lean_substring_extract",
   "lean_substring_front", "lean_substring_get", "lean_substring_isempty",
   "lean_substring_prev", "lean_substring_takewhile", "lean_substring_tostring"]

/-- The Lean declaration exported under a name with `@[export name]`, if
there is exactly one such declaration in the loaded modules. -/
def exportedAs? (name : String) : ExportM (Option Name) := do
  let table ← match (← get).exported with
    | some table => pure table
    | none =>
      let env ← getEnv
      let mut table : Std.HashMap String (Option Name) := {}
      for idx in [0:env.header.moduleNames.size] do
        for (n, exportName) in exportAttr.ext.getModuleEntries env idx do
          let key := exportName.toString (escape := false)
          table :=
            table.insert key (if table.contains key then none else some n)
      modify fun s => { s with exported := some table }
      pure table
  return table[name]?.join

/-- The modules that a module imports, directly or indirectly, together with
the module itself. -/
partial def importClosure (env : Environment) (modIdx : ModuleIdx) :
    Std.HashSet Nat :=
  let rec go (idx : ModuleIdx) (seen : Std.HashSet Nat) : Std.HashSet Nat :=
    if seen.contains idx.toNat then seen
    else
      let imports :=
        (env.header.moduleData[idx.toNat]?.map (·.imports)).getD #[]
      imports.foldl (init := seen.insert idx.toNat) fun seen i =>
        match env.getModuleIdx? i.module with
        | some idx => go idx seen
        | none => seen
  go modIdx {}

/-- The Lean declaration to call in place of a declaration marked
`@[extern "name"]`, when `name` is not a function of the runtime but the name
under which a Lean declaration is exported with `@[export name]`. This is
Lean's way of declaring a function before the module that defines it.

The replacement is only made when the two declarations have parameters and
results of the same types, and when the Lean declaration belongs either to
the module being exported or to one of `imported` (the modules that it
imports, directly or indirectly). Units cannot depend on each other
cyclically, so a unit cannot call a declaration of a module that comes after
it. In the other cases the declaration remains an external function. -/
def exportTarget? (modIdx : ModuleIdx) (imported : Std.HashSet Nat)
    (d : Decl .impure) : ExportM (Option Name) := do
  let .extern data := d.value | return none
  let some (.standard _ fn) := getExternEntryFor data `c | return none
  if runtimeExports.contains fn then return none
  let some target ← exportedAs? fn | return none
  if target == d.name then return none
  let some idx := (← getEnv).getModuleIdxFor? target | return none
  if idx != modIdx && !imported.contains idx.toNat then return none
  let some sig ← getImpureSignature? target | return none
  let sameTypes := sig.params.size == d.params.size && sig.type == d.type
    && (sig.params.zip d.params).all fun (p, q) => p.type == q.type
  return if sameTypes then some target else none

/-- `target` is the Lean declaration to call for an external function that is
replaced by one (see `exportTarget?`). `isClosed` indicates that the
declaration is a closed term moved out of another declaration, that is, a
constant without effects, which is only computed if it is used. -/
def decl (isRoot : Bool) (d : Decl .impure) (target : Option Name := none)
    (isClosed : Bool := false) : M Sexp := do
  let init ← if d.params.isEmpty then initFn? d.name else pure none
  let body ←
    match init, d.value, target with
    | some f, _, _ => pure (.form "init" #[.name f])
    | none, .code c, _ =>
      pure (.block #[.atom (if isClosed then "once" else "code")] #[← code c])
    | none, .extern _, some target =>
      let xs ← args (d.params.map fun p => .fvar p.fvarId)
      let result ← mkFreshFVarId
      let bound ← binder result (.num `_x 1) d.type
      let call := .form "fap" (#[.name target] ++ xs)
      let ret := .form "ret" #[← fv result]
      pure (.block #[.atom "code"] #[.block (#[.atom "let"] ++ bound ++ #[call])
        #[ret]])
    | none, .extern data, none => pure (externName data)
  let ps ← params d.params
  let loc ← declLoc d.name
  return .block #[.atom "decl", .name d.name,
      .atom (if isRoot then "root" else "dep"), ps, .type d.type, loc,
      .atom (inlineAttrStr d.inlineAttr?)]
    #[body]

/-- Whether a name is of the form that Lean's `explicitBoxing` pass gives to a
declaration that it creates to hold a boxed constant scalar. A program may
give such a name to one of its own declarations (see `lower`). -/
def isBoxedConstantName (n : Name) : Bool :=
  match n.eraseMacroScopes with
  | .str _ s => s.startsWith "_boxed_const_"
  | _ => false

/-- The first of `n.stem`, `n.stem_1`, `n.stem_2`, ... that is not `taken`.
This gives a name, used by nothing else, for a declaration that the exporter
creates for the declaration `n`. As with the names that the compiler derives,
the new component comes before the macro scopes of a hygienic name. -/
def freshUnder (taken : Name → Bool) (n : Name) (stem : String) : Name :=
  Id.run do
    let mut name := n ++ Name.mkSimple stem
    let mut i := 0
    while taken name do
      i := i + 1
      name := n ++ Name.mkSimple s!"{stem}_{i}"
    return name

/-- The name of the constant that represents the result of an `initialize`
action. The name is derived from that of the action, and differs from the
name of every declaration. -/
def runName (env : Environment) (action : Name) : Name :=
  freshUnder env.contains action "_run"

/-- Whether the program declares the name. The declarations that the compiler
derives from a declaration, such as its boxed version or its closed terms,
have code but are not constants of the environment. -/
def isDeclared (env : Environment) (n : Name) : Bool := env.contains n

/-- The start of the last component of the name of a closed term that Lean's
`extractClosed` pass creates. The number of the closed term follows it. -/
def closedTermPrefix : String := "_closed_"

/-- Whether a declaration is a closed term that Lean's `extractClosed` pass
moved out of a declaration, when the module was compiled, into a constant
computed on first use. Lean stores these with the code of the mono phase.
However, the code stored for the declaration from which they were extracted
predates that pass, so `lower` moves the same computations out of that code
again (see `useClosedTerms`). A declaration of the program with such a name
is not a closed term.

When the compiler derives a declaration from a hygienic one, such as the
action of an `initialize`, it adds the suffix before the macro scopes of the
name. -/
def isClosedTerm (env : Environment) (n : Name) : Bool :=
  !isDeclared env n
    && match n.eraseMacroScopes with
      | .str _ s =>
        s.startsWith closedTermPrefix
          && (s.drop closedTermPrefix.length).all Char.isDigit
          && s.length > closedTermPrefix.length
      | _ => false

/-- The closed terms to which code of the mono phase refers. -/
partial def closedTerms (env : Environment) (c : Code .pure)
    (acc : Array Name := #[]) : Array Name :=
  match c with
  | .let d k =>
    let acc :=
      match d.value with
      | .const f _ #[] => if isClosedTerm env f then acc.push f else acc
      | _ => acc
    closedTerms env k acc
  | .fun d k _ | .jp d k => closedTerms env k (closedTerms env d.value acc)
  | .cases cs =>
    cs.alts.foldl (init := acc) fun acc a => closedTerms env a.getCode acc
  | _ => acc

/-- The closed term that Lean stored for the computation of a binding, if
its `extractClosed` pass moved that computation out of a declaration when the
module was compiled. The computation consists of the binding and of those on
which it depends, as in `ExtractClosed.visitCode.performExtraction`. It is
looked up in Lean's cache of closed terms, which `exportModule` fills with
the closed terms stored for the module. -/
def closedTermOf? (decl : LetDecl .pure) : CompilerM (Option Name) := do
  let ((), decls) ← (ExtractClosed.extractLetValue decl.value).run #[]
  let decls := decls.reverse.push (.let decl)
  let decls ← decls.mapM Internalize.internalizeCodeDecl |>.run' {}
  let closed := attachCodeDecls decls (.return decls.back!.fvarId)
  let name? := getClosedTermName? (← getEnv) closed.toExpr
  eraseCode closed
  return name?

/-- Replaces each computation that Lean's `extractClosed` pass moved out of
the code, when the module was compiled, by a reference to the closed term
that Lean stored for it. The traversal is that of `ExtractClosed.visitCode`.
Where that function would move a computation out, the computation is moved
out only if Lean stored a closed term for it (see `closedTermOf?`).
Otherwise Lean left it in place, and it is computed at each use. This is the
case throughout a declaration compiled under
`set_option compiler.extract_closed false`, and for a call of a function
that Lean compiled together with the declaration.

The state contains the bindings that the function would move out, but for
which no closed term is stored. Lean left in place every computation that
uses one that it left in place, so such a computation is not looked up. -/
partial def useClosedTerms (code : Code .pure) :
    StateRefT FVarIdSet ExtractClosed.M (Code .pure) := do
  match code with
  | .let decl k =>
    let replace (decl : LetDecl .pure) (k : Code .pure) (name : Name) := do
      let decl ← decl.updateValue (.const name [] #[])
      return code.updateLet! decl (← useClosedTerms k)
    -- An empty array is moved out. An array with a capacity is not, unless
    -- it is the start of an array literal.
    let empty? ←
      match decl.value with
      | .const ``Array.mkEmpty _ #[_, .fvar size]
      | .const ``Array.emptyWithCapacity _ #[_, .fvar size] =>
        match ← findLetValue? (pu := .pure) size with
        | some (.lit (.nat n)) => pure (some (n == 0))
        | _ => pure none
      | _ => pure none
    if empty?.isNone then
      if let some (last, rest) ← ExtractClosed.searchArrayLiteral decl k then
        if let some name ← closedTermOf? last then
          return ← replace last rest name
    let wanted ←
      match empty? with
      | some empty => pure empty
      | none => ExtractClosed.shouldExtractLetValue true decl.value
    if wanted then
      if !decl.value.dependsOn (← get) then
        if let some name ← closedTermOf? decl then
          return ← replace decl k name
      modify (·.insert decl.fvarId)
    return code.updateLet! decl (← useClosedTerms k)
  | .fun decl k _ | .jp decl k =>
    let decl ← decl.updateValue (← useClosedTerms decl.value)
    return code.updateFun! decl (← useClosedTerms k)
  | .cases cases =>
    let alts ← cases.alts.mapMonoM fun alt =>
      return alt.updateCode (← useClosedTerms alt.getCode)
    return code.updateAlts! alts
  | .jmp .. | .return _ | .unreach .. => return code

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

/-- The declaration of which `n` is the `_boxed` version, or `n` itself if it
is not a boxed version. A declaration that the program itself names
`f._boxed` is not a boxed version. -/
def baseName (env : Environment) (n : Name) : Name :=
  match n with
  | .str p "_boxed" => if isDeclared env n then n else p
  | _ => n

/-- The unit that provides a declaration, if the declaration is not compiled
with the current module. -/
def importedFrom? (current : ModuleIdx) (n : Name) : CoreM (Option String) := do
  let env ← getEnv
  let some idx := env.getModuleIdxFor? n | return none
  if idx == current then return none
  let some modName := env.header.moduleNames[idx]? | return none
  -- A function of the runtime is called directly from every unit. A constant
  -- that an `initialize` action computes also has no code, but belongs to its
  -- module.
  let base := baseName env n
  if let some d ← getMonoDecl? base then
    if d.value matches .extern .. && (← initFn? base).isNone then return none
  return some (unitName modName)

/-- A reference to a declaration compiled in another unit. -/
def importDecl (n : Name) (unit : String) : M (Option Sexp) := do
  let base := baseName (← getEnv) n
  let boxed := base != n
  let some sig ← getImpureSignature? base | return none
  -- As Lean does for boxed versions: scalars become objects.
  let boxedType (type : Expr) :=
    match boxed, type with
    | false, _ => type
    | true, .const n _ =>
      if [`obj, `tobj, `tagged, `lcErased].contains n then type
      else if n == `lcVoid then .const `tagged []
      else .const `tobj []
    | true, _ => type
  let ps ← params sig.params boxedType
  return some <| .block #[.atom "decl", .name n, .atom "dep", ps,
      .type (boxedType sig.type), .form "noloc", .atom "default"]
    #[.form "import" #[.str unit]]

/-- Closed terms that have been lowered and are not yet printed. Each has
its text and the declarations to which it refers. -/
abbrev PendingClosedTerms := NameMap (String × Array Name)

/-- Prints those of the declarations `names` that are pending closed terms,
each after the pending closed terms to which it refers. Returns the closed
terms that are still pending, and the declarations to which the printed ones
refer. -/
def printClosedTerms (h : IO.FS.Handle) (names : Array Name)
    (pending : PendingClosedTerms) :
    IO (PendingClosedTerms × Array Name) := do
  let mut pending := pending
  let mut stack := names
  let mut deps := #[]
  while !stack.isEmpty do
    let n := stack.back!
    match pending.find? n with
    | none => stack := stack.pop
    | some (text, refs) =>
      let earlier := refs.filter pending.contains
      if earlier.isEmpty then
        h.putStr text
        pending := pending.erase n
        deps := deps ++ refs
        stack := stack.pop
      else stack := stack ++ earlier
  return (pending, deps)

/-- Exports one module. Returns the modules on which its unit depends: first
those to be initialised before it (see `initImports`), in that order, then the
others to which it refers. -/
def exportModule (modName : Name) (out : System.FilePath) :
    ExportM (Array Name) := do
  -- Auxiliary declarations created during lowering are shared by content,
  -- but those created for another module are not available to this one.
  modifyEnv fun env => auxDeclCacheExt.toEnvExtension.setState env ([], {})
  let env ← getEnv
  let some modIdx := env.getModuleIdx? modName
    | throwError "module {modName} is not loaded; check that {modName}.olean \
      is in LEAN_PATH"
  let (roots, mliState) ← selectRoots modIdx
  let types : NameMap Root :=
    roots.foldl (fun m root => m.insert root.decl root) {}
  let h ← IO.FS.Handle.mk out .write
  h.putStr (Sexp.form "lcnf" #[.num formatVersion, .hint modName]).render
  let initialisers ← initialisers modIdx
  let actions := initialisers.filterMap fun (n, isAction) =>
    if isAction then some n else none
  -- Every declaration of the module is compiled, since other modules may
  -- refer to any of them.
  let all := (monoExt.getModuleIREntries env modIdx
      ++ monoExt.getModuleEntries env modIdx).map (·.name)
  let own := all.filter (!isClosedTerm env ·)
  -- The closed terms that Lean moved out of the declarations of the module
  -- when it compiled them. Lean's cache of closed terms, which is indexed by
  -- their code, is made to contain exactly these (see `closedTermOf?`).
  -- They are lowered first, each after those to which it refers, since the
  -- values of the known ones are used in the code that refers to them (see
  -- `knownValue`). A closed term is printed before the first declaration
  -- that refers to it, and after the closed terms to which it refers, from
  -- which the translator classifies it. The declarations to which it refers
  -- are visited at that point. The other declarations are then in the same
  -- order as if their closed terms were part of them. The translator
  -- computes the constants of the unit in an order that depends on the
  -- order of the declarations.
  --
  -- The closed terms that Lean moved out of `main` stay in `main` (see
  -- `lower`). They are in the cache, since Lean makes a later declaration
  -- that contains the same computation refer to the closed term of `main`.
  -- Such a closed term is lowered when a declaration that refers to it has
  -- been visited. The other closed terms of `main` are not exported.
  modifyEnv fun env => closedTermCacheExt.setState env {}
  let mut closed := #[]
  for n in all do
    if isClosedTerm env n then
      if let some { value := .code c, .. } ← getMonoDecl? n then
        modifyEnv (cacheClosedTermName · c.toExpr n)
        if n.getPrefix != `main then closed := closed.push n
  let mut pending : PendingClosedTerms := {}
  let mut vals := #[]
  let mut entry : Option String := none
  let mut todo := own.reverse ++ actions.reverse ++ roots.reverse.map (·.decl)
  let mut done : NameSet := {}
  let mut used : NameSet := {}
  let mut inductives : NameSet := {}
  let mut knownConsts : NameMap Known := {}
  let mut imported : Option (Std.HashSet Nat) := none
  while !closed.isEmpty || !todo.isEmpty || !pending.isEmpty do
    if closed.isEmpty && todo.isEmpty then
      -- Closed terms to which no declaration printed after them refers.
      let names := pending.toArray.map (·.1)
      (pending, todo) ← printClosedTerms h names pending
      continue
    let n := if closed.isEmpty then todo.back! else closed.back!
    if closed.isEmpty then todo := todo.pop else closed := closed.pop
    if done.contains n then continue
    if let some unit ← importedFrom? modIdx n then
      if let some idx := env.getModuleIdxFor? n then
        used := used.insert env.header.moduleNames[idx]!
      done := done.insert n
      match ← (importDecl n unit).run' {} with
      | some s => h.putStr s.render
      | none => h.putStr (Sexp.form "missing" #[.name n]).render
      continue
    let n := baseName env n
    if done.contains n then continue
    let d? ← getMonoDecl? n
    if let some { value := .code c, .. } := d? then
      let earlier := (closedTerms env c).filter (!done.contains ·)
      if isClosedTerm env n && !earlier.isEmpty then
        closed := closed.push n ++ earlier
        continue
    done := done.insert n
    match d? with
    | some d =>
      let ((ds, once), state) ← inDecl modName d.name <|
        (lower d).run { inductives, knownConsts }
      let mut state := state
      let mut text := ""
      let mut refs := #[]
      for d' in ds do
        let mut target := none
        if d'.value matches .extern .. then
          let closure := imported.getD (importClosure env modIdx)
          imported := some closure
          target ← exportTarget? modIdx closure d'
        let root := types.get? d'.name
        let (s, state') ← inDecl modName d'.name <|
          (decl root.isSome d' target (once.contains d'.name)).run state
        state := state'
        done := done.insert d'.name
        text := (s.renderTo text).push '\n'
        if let some root := root then
          let ty := valTy root.ty d'
          vals := vals.push (root.name, ty)
          if root.name == `main then entry := some (entryPoint ty)
        match ← if d'.params.isEmpty then initFn? d'.name else pure none with
        | some f => refs := refs.push f
        | none =>
          match d'.value, target with
          | .code c, _ => refs := deps c refs
          | .extern .., some f => refs := refs.push f
          | .extern .., none => pure ()
      if isClosedTerm env n then
        pending := pending.insert n (text, refs)
      else
        let (rest, earlier) ← printClosedTerms h refs pending
        pending := rest
        h.putStr text
        todo := todo ++ earlier ++ refs
      inductives := state.inductives
      knownConsts := state.knownConsts
    | none => h.putStr (Sexp.form "missing" #[.name n]).render
  -- An action is presented as a constant holding its (unit) result.
  for n in actions do
    let loc ← declLoc n
    h.putStr (Sexp.block #[.atom "decl", .name (runName env n), .atom "dep",
        .packed #[], .str "tobj", loc, .atom "default"]
      #[.form "init" #[.name n]]).render
  let order := initialisers.map fun (n, isAction) =>
    Sexp.name (if isAction then runName env n else n)
  for typeName in inductives.toArray.qsort Name.lt do
    let decl? ← try inductiveDecl typeName catch e =>
      throwError "module {modName}: {e.toMessageData}"
    if let some decl := decl? then h.putStr decl.render
  -- An empty order is written `(init-order )`, with a space.
  let order := if order.isEmpty then #[.atom ""] else order
  h.putStr (Sexp.form "init-order" order).render
  h.flush
  writeMli modName (out.withExtension "mli") mliState vals
  -- The driver relies on this file alone to decide how to run `main`. The
  -- file contains `none` for a module that does not declare `main`.
  IO.FS.writeFile (out.withExtension "main") (entry.getD "none" ++ "\n")
  for idx in mliState.foreignModules do
    used := used.insert env.header.moduleNames[idx]!
  let first := (← initImports modIdx).map fun idx =>
    env.header.moduleNames[idx]!
  return first ++ used.toArray.filter (!first.contains ·)

/-- Writes the modules returned by `exportModule`, one to a line. -/
def writeDeps (file : System.FilePath) (used : Array Name) : IO Unit :=
  IO.FS.writeFile file ("\n".intercalate (used.map toString).toList ++ "\n")

/-- Units that the unit of a Lean module must not replace, other than those
of the Lean runtime. These are the units of OxCaml's libraries that every
program contains or that the runtime uses, and `Obj`, which OxCaml code names
without the prefix `Stdlib`. The generated interfaces name units of the
runtime (`Lean_types` and `Lean_value`), which `checkUnitName` recognises by
their prefix. -/
def reservedUnits : List String :=
  ["Obj", "Stdlib", "Std_exit", "Unix", "UnixLabels"]

/-- Fails if the unit of a module cannot be compiled or linked. This is the
case if its name is not a valid OxCaml module name, or if it is the name of a
unit of OxCaml's libraries or of the Lean runtime (`Lean_types`,
`Lean_runtime`, ...). It is also the case if the unit could be that of
another module. The name of a unit joins the components of the name of its
module with two underscores (see `unitName`). Two modules therefore have
different units, up to the case of letters, provided that no component
starts or ends with an underscore or contains two consecutive ones. -/
def checkUnitName (modName : Name) : CoreM Unit := do
  let unit := unitName modName
  let isIdent := unit.front.isUpper && unit.front.toNat < 128
    && unit.all fun c =>
      (c.isAlphanum && c.toNat < 128) || c == '_' || c == '\''
  if !isIdent then
    throwError "module {modName} maps to the OxCaml unit {unit}; expected \
      an ASCII letter, then letters, digits, underscores or apostrophes: \
      rename the module"
  let isAmbiguous := modName.components.any fun component =>
    let s := component.toString (escape := false)
    s.startsWith "_" || s.endsWith "_" || (s.splitOn "__").length > 1
  if isAmbiguous then
    throwError "module {modName} maps to the OxCaml unit {unit}, which could \
      also be the unit of another module; expected no component that starts \
      or ends with an underscore or contains two consecutive underscores: \
      rename the module"
  let isRuntime := unit.startsWith "Lean_" && !unit.startsWith "Lean__"
  if reservedUnits.contains unit || unit.startsWith "Stdlib__" || isRuntime
      || unit.startsWith "Camlinternal" then
    throwError "module {modName} maps to the OxCaml unit {unit}, a name \
      reserved for OxCaml's libraries and the Lean runtime (Stdlib, Unix, \
      Lean_..., ...): rename the module"

/-- Fails because the modules `m'` and `m`, whose units have the same name up
to the case of letters, cannot both be compiled. -/
def sameUnitError (m' m : Name) : CoreM α :=
  if unitName m' == unitName m then
    throwError "modules {m'} and {m} both map to the OxCaml unit \
      {unitName m}: rename one of them"
  else
    throwError "modules {m'} (unit {unitName m'}) and {m} (unit {unitName m}) \
      would have files of the same name on a case-insensitive file system: \
      rename one of them"

structure ClosureState where
  /-- The modules visited, indexed by the names of their units in lower case,
  since files whose names differ only in case can be the same file. -/
  units : Std.HashMap String Name := {}
  /-- The units all of whose dependencies have been visited, in the order in
  which this happened. -/
  order : Array String := #[]

/-- Exports the given modules, and every module on which their units depend
transitively, into a directory as `UNIT.lcnf` and `UNIT.mli`. `UNIT.deps`
lists the modules on which a unit depends, as returned by `exportModule`, and
a module is skipped if this file already exists. Returns the units needed, in
an order in which they can be compiled and linked. In this order, the modules
that have initialisers are in the order in which Lean initialises them. -/
partial def exportClosure (dir : System.FilePath) (roots : List Name) :
    ExportM (Array String) := do
  let rec visit (m : Name) : StateT ClosureState ExportM Unit := do
    let unit := unitName m
    match (← get).units[unit.toLower]? with
    | some m' => if m' == m then return else sameUnitError m' m
    | none => pure ()
    checkUnitName m
    modify fun s => { s with units := s.units.insert unit.toLower m }
    let deps := dir / s!"{unit}.deps"
    let used ←
      if ← deps.pathExists then
        pure ((← IO.FS.lines deps).map String.toName)
      else
        let used ← exportModule m (dir / s!"{unit}.lcnf")
        writeDeps deps used
        pure used
    for d in used do
      if !d.isAnonymous then visit d
    modify fun s => { s with order := s.order.push unit }
  let ((), state) ← (roots.forM visit).run {}
  return state.order

/-- Adds to `seen` a module and the modules that it imports at run time,
directly or indirectly. Modules imported with `meta import` are excluded,
since Lean only needs them to compile the modules that import them (see
`initImports`). -/
partial def runtimeImports (env : Environment) (idx : Nat)
    (seen : Std.HashSet Nat) : Std.HashSet Nat :=
  if seen.contains idx then seen
  else
    let imports := (env.header.moduleData[idx]?.map (·.imports)).getD #[]
    imports.foldl (init := seen.insert idx) fun seen i =>
      if i.isMeta then seen
      else
        match env.getModuleIdx? i.module with
        | some j => runtimeImports env j.toNat seen
        | none => seen

/-- The given modules and all those that they import at run time, directly
or indirectly, sorted by name. -/
def withImports (modNames : List Name) : CoreM (List Name) := do
  let env ← getEnv
  let mut indices : Std.HashSet Nat := {}
  for m in modNames do
    match env.getModuleIdx? m with
    | some idx => indices := runtimeImports env idx.toNat indices
    | none => throwError "module {m} is not loaded"
  let names := indices.toList.filterMap fun i => env.header.moduleNames[i]?
  return (names.toArray.qsort Name.lt).toList

/-- Exports one module into `out`, with `UNIT.deps` beside it, regardless of
what is already on disk. Every other module that it imports at run time or
needs must already have been exported, as shown by its `UNIT.deps` in
`library` or in one of `known`. That file must be in only one of these
directories, otherwise Lean and OxCaml could each use a different copy. The
imports are checked as named in the header, since a use that is optimised
away leaves no trace in the set of modules that the module needs. -/
def exportOnly (out library : System.FilePath) (known : List System.FilePath)
    (m : Name) : ExportM Unit := do
  checkUnitName m
  let used ← exportModule m out
  let env ← getEnv
  let imports :=
    match env.getModuleIdx? m with
    | some idx =>
      ((env.header.moduleData[idx.toNat]?.map (·.imports)).getD #[]).filterMap
        fun i => if i.isMeta then none else some i.module
    | none => #[]
  -- A directory named twice, or by two different paths, is counted once.
  let mut dirs : Array System.FilePath := #[]
  let mut seen : Std.HashSet String := {}
  for dir in library :: known do
    let real ← try (·.toString) <$> IO.FS.realPath dir
      catch _ => pure dir.toString
    unless seen.contains real do
      seen := seen.insert real
      dirs := dirs.push dir
  let mut checked : Std.HashSet Name := {}
  let mut units : Std.HashMap String Name := { (unitName m |>.toLower, m) }
  for d in imports ++ used do
    if d.isAnonymous || checked.contains d then continue
    checked := checked.insert d
    let unit := unitName d
    if let some d' := units[unit.toLower]? then
      if d' != d then sameUnitError d' d
    units := units.insert unit.toLower d
    let found ← dirs.toList.filterM fun dir =>
      (dir / s!"{unit}.deps").pathExists
    match found with
    | [_] => continue
    | first :: second :: _ =>
      throwError "module {m} imports or needs the module {d}, which is \
        compiled in both {first} and {second} ({unit}.deps is in both): Lean \
        and OxCaml could each use a different one. Keep only one."
    | [] =>
    let olean ← try some <$> findOLean d catch _ => pure none
    let isUsers := olean.any fun olean =>
      known.any fun dir => olean.toString.startsWith s!"{dir}/"
    if isUsers then
      throwError "module {m} needs the module {d}, which was compiled by \
        Lean ({olean.getD ""}) but not by ocamlopt -c: compile it with \
        ocamlopt -c -lean-library {library} first."
    else
      throwError "module {m} needs the module {d}, which is not in the Lean \
        library {library} ({unit}.deps is not there) nor compiled by \
        ocamlopt in a directory given with -I. If it is a module of Lean's \
        libraries, make a library that has it, with -lean-make-library and \
        -lean-modules naming it or a module that imports it; if it is a \
        module of yours, compile it first and name its directory with -I."
  writeDeps (out.withExtension "deps") used

end LcnfExport

/-- What to export, and where: see the usage at the top. -/
inductive Mode where
  | single (modName : Name) (out : String)
  | closure (dir : String) (imports : Bool) (modNames : List Name)
  | only (out library : String) (known : List String) (modName : Name)

/-- The modules named on the command line, which the exporter imports. -/
def Mode.modNames : Mode → List Name
  | .single m _ | .only _ _ _ m => [m]
  | .closure _ _ ms => ms

/-- The name of a module from its components separated by dots, as the driver
writes it. Each component is a string, even one made only of digits, as in
the name that Lean derives from the path of a file. -/
def moduleName (s : String) : Name :=
  (s.splitOn ".").foldl Name.mkStr .anonymous

/-- The `--known DIR` options, then the module. -/
def parseKnown : List String → Option (List String × String)
  | "--known" :: dir :: rest =>
    (parseKnown rest).map fun (known, m) => (dir :: known, m)
  | [m] => some ([], m)
  | _ => none

/-- The mode given by the command line. -/
def parseArgs : List String → Option Mode
  | "--closure" :: dir :: "--imports" :: mods@(_ :: _) =>
    some (.closure dir true (mods.map moduleName))
  | "--closure" :: dir :: mods@(m :: _) =>
    if m == "--imports" then none
    else some (.closure dir false (mods.map moduleName))
  | "--only" :: out :: "--library" :: library :: rest =>
    (parseKnown rest).map fun (known, m) =>
      .only out library known (moduleName m)
  | "--closure" :: _ | "--only" :: _ => none
  | [modName, out] => some (.single (moduleName modName) out)
  | _ => none

def main (args : List String) : IO UInt32 := do
  let some mode := parseArgs args
    | IO.eprintln s!"LcnfExport: expected MODULE OUTPUT.lcnf, \
        --closure DIR [--imports] MODULE [MODULE ...] or --only OUTPUT.lcnf \
        --library DIR [--known DIR]... MODULE; got {" ".intercalate args}"
      return 1
  let modNames := mode.modNames
  let imports := modNames.toArray.map fun m => { module := m : Import }
  let env? ←
    try
      -- No initialiser is run, because the export must not run code that
      -- compiling the module with Lean would not run. (Under `module`, Lean
      -- does not even run the initialisers of the modules imported for run
      -- time.) The state of Lean's environment extensions is built from the
      -- imported entries as `importModules (loadExts := true)` builds it,
      -- except that the `init` declarations are not run. The extensions
      -- declared by imported modules are therefore not registered, and the
      -- export reads none of them. The state of the pass manager is not
      -- built either, since that would run the installers of compiler passes
      -- (`@[cpass]`), which are code of the user's modules. Those passes are
      -- therefore not applied.
      initSearchPath (← findSysroot)
      let mut env ← importModules imports {}
      for ext in ← persistentEnvExtensionsRef.get do
        if ext.name == `Lean.Compiler.LCNF.passManagerExt then continue
        let old := ext.toEnvExtension.getState (asyncMode := .sync) env
        let state ← ext.addImportedFn old.importedEntries { env, opts := {} }
        env := ext.toEnvExtension.setState (asyncMode := .sync)
          (log := .unlogged) env { old with state }
      pure (some env)
    catch e =>
      IO.eprintln s!"LcnfExport: while importing \
        {" ".intercalate (modNames.map toString)} for export: {e}"
      pure none
  let some env := env? | return 1
  let ctx : Core.Context :=
    { fileName := "<lcnf-export>", fileMap := default, maxHeartbeats := 0 }
  let act : LcnfExport.ExportM Unit :=
    match mode with
    | .closure dir imports modNames => do
      let roots ←
        if imports then LcnfExport.withImports modNames else pure modNames
      let order ← LcnfExport.exportClosure dir roots
      IO.FS.writeFile (System.FilePath.mk dir / "ORDER")
        ("\n".intercalate order.toList ++ "\n")
    | .only out library known m =>
      LcnfExport.exportOnly out library (known.map System.FilePath.mk) m
    | .single m out => do
      let _ ← LcnfExport.exportModule m out
  let stage :=
    match mode with
    | .closure dir .. => s!"while exporting into {dir}"
    | .only out _ _ m | .single m out => s!"while exporting {m} into {out}"
  match ← ((act.run' {}).run ctx { env }).toBaseIO with
  | .ok _ => return 0
  | .error e =>
    IO.eprintln s!"LcnfExport: {stage}: {← e.toMessageData.toString}"
    return 1
