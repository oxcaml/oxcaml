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
Dumps the code of a Lean module, and everything it depends on, as
s-expressions for [ocamlopt] to translate into Flambda 2.

The code is taken from the end of the mono phase of the Lean compiler (so
after lambda lifting) and then put through Lean's own [extractClosed],
[toImpure] and [explicitBoxing] passes, so that closed terms are moved out of
the declarations that use them, and constructor layouts and boxing are decided,
by Lean; no reference counting has been inserted at that point.

A floating-point number that Lean's library computes from literals is
computed here, by that library, and written as a literal.

The file ends with a table of the inductive types whose constructors the code
mentions: the constructors of each, in Lean's order, with Lean's layouts. Code
refers to constructors by name; how they are numbered at run time is decided
by the translator.

An OxCaml interface for the module is written alongside (see
LcnfInterface.lean): it has one value for each declaration marked [root], in
the order they appear in the output. So is a file that says how a program
runs the module's [main] (see [entryPoint] there), or that it has none.

Usage: lean --run LcnfExport.lean MODULE OUTPUT.lcnf
       lean --run LcnfExport.lean --closure DIR [--imports] MODULE...
       lean --run LcnfExport.lean --only OUTPUT.lcnf --library DIR
         [--known DIR]... MODULE
(with LEAN_PATH giving the directories of MODULE.olean and
LcnfInterface.olean; the first form also writes OUTPUT.mli and OUTPUT.main;
the second writes UNIT.lcnf, UNIT.mli, UNIT.main and UNIT.deps for each
module needed, and DIR/ORDER, and with --imports the modules needed include
all those that the named modules import at run time (not with meta import),
directly or not; the third writes
OUTPUT.mli, OUTPUT.main and OUTPUT.deps for MODULE only, and fails unless
every module that MODULE needs has its UNIT.deps in the library or in one of
the known directories)
-/
import LcnfInterface
import Lean
open Lean Compiler LCNF
open LcnfInterface

namespace LcnfExport

def hexDigit (n : Nat) : Char :=
  if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)

def quoteBytes (bytes : ByteArray) : String := Id.run do
  let mut out := "\""
  for b in bytes.data do
    if b == 34 then out := out ++ "\\\""
    else if b == 92 then out := out ++ "\\\\"
    else if b >= 32 && b < 127 then out := out.push (Char.ofNat b.toNat)
    else
      out := (out ++ "\\x").push (hexDigit (b.toNat / 16))
        |>.push (hexDigit (b.toNat % 16))
  return out ++ "\""

def quote (s : String) : String := quoteBytes s.toUTF8

/-- A name for people to read: a hint, not an identifier. -/
def display (n : Name) : String := quote (n.toString (escape := false))

/-- A component of a name that is a string: a dot or a backslash gets a
backslash before it, and [\#] comes first if there are only digits. -/
def nameComponent (s : String) : String :=
  let escaped := s.foldl (init := "") fun out c =>
    if c == '.' || c == '\\' then (out.push '\\').push c else out.push c
  if !s.isEmpty && s.all Char.isDigit then "\\#" ++ escaped else escaped

/-- A name as text, such that different names give different texts: the
components separated by dots, those that are numbers in decimal. Most names
come out as Lean prints them. -/
def nameText : Name → String
  | .anonymous => "\\@"
  | .str .anonymous s => nameComponent s
  | .str p s => nameText p ++ "." ++ nameComponent s
  | .num .anonymous n => toString n
  | .num p n => nameText p ++ "." ++ toString n

/-- The name of a declaration, a constructor or a type. -/
def qname (n : Name) : String := quote (nameText n)

def tyStr (e : Expr) : String :=
  match e with
  | .const n _ => qname n
  | _ => quote (toString e)

/-- A value that is known when exporting: a literal, or what a function of
Lean's library gives for known values. -/
inductive Known where
  | nat (n : Nat)
  | int (i : Int)
  | bool (b : Bool)
  | uint32 (n : UInt32)
  | uint64 (n : UInt64)
  | float (x : Float)
  | float32 (x : Float32)

/-- The value of a mono value whose arguments are all known, for the
functions that make floating-point numbers out of literals. They are computed
by calling the function itself, so the result is the one that the compiled
call would give, bit for bit. [known] has the variables in scope and [consts]
the closed terms whose values are known. -/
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
lowered code, which gives its bits. There is none for a NaN, whose bits Lean
does not give. -/
def Known.literal? (type : Expr) : Known → Option String
  | .float x =>
    if type == ImpureType.float && !x.isNaN then some s!"(f64 {x.toBits})"
    else none
  | .float32 x =>
    if type == ImpureType.float32 && !x.isNaN then some s!"(f32 {x.toBits})"
    else none
  | _ => none

structure State where
  fvars : Std.HashMap FVarId Nat := {}
  /-- The variables bound to known values, recorded from the mono code. -/
  known : Std.HashMap FVarId Known := {}
  /-- The closed terms, among those moved out of the declarations printed so
  far, whose values are known. -/
  knownConsts : NameMap Known := {}
  /-- Types being matched on, by scrutinee, recorded from the mono code. -/
  casesTypes : Std.HashMap FVarId Name := {}
  /-- The types of the arguments of [getObjTagNat], by the variable bound to
  the result, recorded from the mono code. -/
  ctorIdxTypes : Std.HashMap FVarId Name := {}
  /-- The inductive types mentioned by the code printed so far. -/
  inductives : NameSet := {}

abbrev M := StateRefT State CoreM

/-- What is computed once for all the modules exported by one run. -/
structure Shared where
  /-- See [initImports]. -/
  initImports : Std.HashMap Nat (Array ModuleIdx) := {}
  /-- The Lean declarations marked [@[export name]], by that name; [none] for
  a name that more than one declaration is exported under. Computed when
  first needed. -/
  exported : Option (Std.HashMap String (Option Name)) := none
  /-- See [onceBases]. Computed when first needed. -/
  onceBases : Option NameSet := none

abbrev ExportM := StateRefT Shared CoreM

def fv (x : FVarId) : M String := do
  match (← get).fvars[x]? with
  | some n => return toString n
  | none =>
    let n := (← get).fvars.size
    modify fun s => { s with fvars := s.fvars.insert x n }
    return toString n

def binder (x : FVarId) (name : Name) (type : Expr) : M String :=
  return s!"{← fv x} {display name} {tyStr type}"

def arg : Arg .impure → M String
  | .fvar x => fv x
  | _ => pure "erased"

def args (xs : Array (Arg .impure)) : M String := do
  let mut out := ""
  for x in xs do out := out ++ " " ++ (← arg x)
  return out

def mention (typeName : Name) : M Unit :=
  modify fun s => { s with inductives := s.inductives.insert typeName }

/-- The inductive type of a constructor. The objects that hold the fields
which do not fit into a constructor object have the name of a constructor
that does not exist. -/
def ctorType? (ctorName : Name) : CoreM (Option Name) := do
  let some (.ctorInfo info) := (← getEnv).find? ctorName | return none
  return some info.induct

def ctorRef (i : CtorInfo) : M String := do
  if let some typeName ← ctorType? i.name then mention typeName
  return qname i.name

/-- The entry of an inductive type in the table: its constructors in Lean's
order, each with its index, the sizes of its object (pointer fields,
word-sized scalars, bytes of other scalars) and the byte offsets and types of
those other scalars. Fails if Lean cannot give the layout of a constructor:
the code builds or matches on its values. -/
def inductiveDecl (typeName : Name) : CoreM String := do
  let some (.inductInfo info) := (← getEnv).find? typeName | return ""
  let mut out := s!"(inductive {qname typeName}"
  for c in info.ctors do
    let ⟨i, fields⟩ ← try getCtorLayout c catch e =>
      throwError "no layout for the constructor {c} of the type {typeName}, \
        which the code uses: {e.toMessageData}"
    let mut scalars := ""
    for f in fields do
      if let .scalar _ offset type := f then
        scalars := scalars ++ s!" ({offset} {tyStr type})"
    out := out ++ s!"\n(ctor {qname i.name} {i.cidx} {i.size} {i.usize} \
      {i.ssize} (scalars{scalars}))"
  return out ++ ")\n"

def lit : LitValue → String
  | .nat n => s!"(nat {quote (toString n)})"
  | .str s => s!"(str {quote s})"
  | .uint8 n => s!"(u8 {n})"
  | .uint16 n => s!"(u16 {n})"
  | .uint32 n => s!"(u32 {n})"
  | .uint64 n => s!"(u64 {n})"
  | .usize n => s!"(usize {n})"
  | .byteArray bytes => s!"(bytes {quoteBytes bytes})"

/-- Fails on an operation that the lowered code cannot contain: Lean's passes
up to [explicitBoxing] make none, as they insert no reference counting and
reuse no memory. -/
def unexpected (operation : String) : M α :=
  throwError "unexpected {operation} in the code after explicitBoxing"

def value : LetValue .impure → M String
  | .lit v => pure (lit v)
  | .erased => pure "(erased)"
  | .fvar f xs => return s!"(ap {← fv f}{← args xs})"
  | .ctor i xs _ => do
    match ← ctorType? i.name with
    | some typeName =>
      mention typeName
      return s!"(mk {qname i.name}{← args xs})"
    | none => return s!"(object {i.cidx}{← args xs})"
  | .oproj i x _ => return s!"(oproj {i} {← fv x})"
  | .uproj i x _ => return s!"(uproj {i} {← fv x})"
  | .sproj n off x _ => return s!"(sproj {n} {off} {← fv x})"
  | .fap f xs _ => return s!"(fap {qname f}{← args xs})"
  | .pap f xs _ => return s!"(pap {qname f}{← args xs})"
  | .box ty x _ => return s!"(box {tyStr ty} {← fv x})"
  | .unbox x _ => return s!"(unbox {← fv x})"
  | .reset .. => unexpected "reset"
  | .reuse .. => unexpected "reuse"
  | .isShared .. => unexpected "isShared"
  | .proj .. => unexpected "projection of a structure"
  | .const .. => unexpected "reference to a constant (not a call)"

/-- Text in pieces. Code is printed as pieces that are joined once, at the
end: joining strings at each level of nesting would copy the text of a
continuation once for every binding before it. -/
inductive Text where
  | str (s : String)
  | cat (ts : Array Text)
  deriving Inhabited

instance : Coe String Text := ⟨.str⟩

/-- [acc] followed by the pieces of a text. -/
partial def Text.appendTo (acc : String) : Text → String
  | .str s => acc ++ s
  | .cat ts => ts.foldl appendTo acc

/-- Variables are numbered in the order in which this function meets them,
which is not always the order in which they are printed. -/
partial def code : Code .impure → M Text
  | .let d k => do
    let v ← value d.value
    -- A call that computes the constructor index of its argument says so.
    let v ←
      match (← get).ctorIdxTypes[d.fvarId]?, d.value with
      | some typeName, .fap _ #[_, .fvar x] _ =>
        if typeName == ``lcAny then
          throwError "cannot compile a constructor index ([T.ctorIdx], which \
            derived instances also use): Lean's compiled code has lost the \
            type of the value (lcAny) and the exporter cannot work it out \
            from the code around it, for instance when a type parameter of \
            the function that returned the value is fixed only by an \
            instance argument. Compute the index in a @[noinline] function \
            whose parameter has the inductive type, and call that."
        mention typeName
        pure s!"(ctoridx {qname typeName} {← fv x} {v})"
      | _, _ => pure v
    -- A floating-point number that is known is a literal.
    let v :=
      ((← get).known[d.fvarId]?.bind (Known.literal? d.type)).getD v
    let head := s!"(let {← binder d.fvarId d.binderName d.type} {v}\n"
    return .cat #[head, ← code k, ")"]
  | .jp d k => do
    let mut ps := ""
    for p in d.params do
      ps := ps ++ s!"({← binder p.fvarId p.binderName p.type})"
    let head := s!"(jp {← fv d.fvarId} ({ps})\n"
    let body ← code d.value
    return .cat #[head, body, "\n", ← code k, ")"]
  | .jmp j xs => return s!"(jmp {← fv j}{← args xs})"
  | .cases c => do
    -- The type matched on: that of the constructor of any alternative, or
    -- failing that what the mono code said about the variable.
    let fromAlts ← c.alts.findSomeM? fun a => do
      match a with
      | .ctorAlt i _ _ => ctorType? i.name
      | _ => return none
    let type ←
      match fromAlts <|> (← get).casesTypes[c.discr]? with
      | some typeName =>
        mention typeName
        pure s!" {qname typeName}"
      | none => pure ""
    let mut alts : Array Text := #[]
    for a in c.alts do
      match a with
      | .ctorAlt i k _ =>
        let head := s!"\n(alt {← ctorRef i} "
        alts := alts ++ #[.str head, ← code k, ")"]
      | .default k => alts := alts ++ #[.str "\n(default ", ← code k, ")"]
    let head := s!"(cases {← fv c.discr}{type}"
    return .cat (#[.str head] ++ alts ++ #[.str ")"])
  | .return x => return s!"(ret {← fv x})"
  | .unreach _ => return "(unreach)"
  | .uset x i y k _ => do
    let head := s!"(uset {← fv x} {i} {← fv y}\n"
    return .cat #[head, ← code k, ")"]
  | .sset x n off y ty k _ => do
    let head := s!"(sset {← fv x} {n} {off} {← fv y} {tyStr ty}\n"
    return .cat #[head, ← code k, ")"]
  | .oset .. => unexpected "oset"
  | .setTag .. => unexpected "setTag"
  | .inc .. => unexpected "inc"
  | .dec .. => unexpected "dec"
  | .del .. => unexpected "del"
  | .fun .. => unexpected "local function"

/-- The type whose constructor index a mono value computes: Lean implements
[T.ctorIdx] as [getObjTagNat], the tag of the object, and inlines it. The type
is that of the argument. Types implemented by the runtime are left to it. -/
def ctorIdxType? (types : Std.HashMap FVarId Expr) :
    LetValue .pure → Option Name
  | .const ``getObjTagNat _ #[_, .fvar x] _ =>
    match (types[x]?.map (·.getAppFn) : Option Expr) with
    | some (.const typeName _) =>
      if isRuntimeBuiltinType typeName then none else some typeName
    | _ => none
  | _ => none

/-- Whether a type that has been recovered says more than [lcAny] does to
what goes by the types of variables: it is an inductive type, applied or
not, or a function type, whose result may be one (see [matchType]). -/
def isKnownType (env : Environment) (type : Expr) : Bool :=
  match type.getAppFn with
  | .const typeName _ => (env.find? typeName matches some (.inductInfo _))
  | .forallE .. => true
  | _ => false

/-- Whether a type mentions [lcAny]: Lean gives that type to whatever mentions
a type parameter that the code no longer has, so [lcAny → lcAny] for a
function [α → β]. -/
def hasAny (type : Expr) : Bool := (type.find? (·.isAny)).isSome

/-- The type to give a variable that the mono code types [declared], when the
code around it says that it is of type [recovered]: [recovered] if it says
more, that is if [declared] is [lcAny] and [recovered] is known (see
[isKnownType]), or if [declared] mentions [lcAny] and [recovered] does not.
Otherwise [declared], which is never replaced by a type that says less. -/
def refine (env : Environment) (declared : Expr) : Option Expr → Expr
  | some recovered =>
    if (declared.isAny && isKnownType env recovered)
        || (hasAny declared && !hasAny recovered) then recovered
    else declared
  | none => declared

/-- The type of the result of applying a function of type [type] to [n]
arguments, if that type says so. -/
def appliedType? (type : Expr) : Nat → Option Expr
  | 0 => some type
  | n + 1 =>
    match type with
    | .forallE _ _ body _ =>
      if body.hasLooseBVars then none else appliedType? body n
    | _ => none

/-- The types of the fields of a constructor in a value of type [type]: those
that the type of the constructor gives them, with the parameters of [type] in
place of its own, as the mono code has types. That matters: a field whose type
is a structure with one field is, in that code, a value of the type of that
field. Nothing if [type] is not the type of the constructor applied to its
parameters. -/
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

/-- [types] with the fields [ps] of the alternative for a constructor in a
match on [discr]. Where Lean makes the match itself, for a projection, it gives
the type [lcAny] to whatever in the type of a field mentions a parameter of the
inductive type: the second component of a [Nat × Paint] is one, and a field
[α → β] of a structure [Env α β] is [lcAny → lcAny]. Such a field gets the type
that the constructor gives it at the type of [discr], if that says more (see
[refine]), so that what the code computes from the field knows what it is (see
[ctorIdxType?]). -/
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

/-- The type of field [idx] of a structure [typeName] in a value of type
[type] (see [fieldTypes?]). -/
def projType? (typeName : Name) (idx : Nat) (type : Expr) :
    CoreM (Option Expr) := do
  let some (.inductInfo info) := (← getEnv).find? typeName | return none
  let [ctorName] := info.ctors | return none
  return (← fieldTypes? ctorName type).bind (·[idx]?)

/-- What the variables of [pattern] stand for if it is the type [actual], added
to [found]: the two are compared where both apply the same type to as many
arguments, and where both are functions whose result does not depend on their
argument. A variable keeps what was found for it first, and nothing is found
in a type that is not known. -/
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

/-- The function that [f] is the version of without the parameters that are
not used, if it is one ([f._redArg], which Lean calls in place of [f]), and for
each argument of that version the parameter of the function that it is for;
or [f], with its parameters in order. -/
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

/-- The type of the result of a call of [f] whose arguments have the types
that [types] gives, where the code only says [lcAny]: Lean says so for the
result of a function whose type depends on its type parameters once it has
dropped them from the call, as it does in [List.head!._redArg]. The type is
then what the function was declared to return, with what the types of the
arguments say about its type parameters, as the mono code has types (see
[fieldTypes?]); nothing if that leaves any of them unknown. -/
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

/-- Records what the mono code says that the lowered code no longer does.
[types] has the types of the variables in scope and [known] those whose
values are known, which include a Boolean in the branches of a match on it
(where Lean uses it for the constant). Returns the value of the code, if
known. -/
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
    -- The type of a call of a function, of a local function, or of a
    -- projection, from the types of what it is computed from.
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

def externName (d : ExternAttrData) : String :=
  match getExternEntryFor d `c with
  | some (.standard _ fn) => s!"(extern {quote fn})"
  | some (.inline _ pat) => s!"(extern-inline {quote pat})"
  | _ => "(extern-opaque)"

def params (ps : Array (Param .impure)) : M String := do
  let mut out := ""
  for p in ps do out := out ++ s!"({← binder p.fvarId p.binderName p.type})"
  return out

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

/-- Where an initialiser is declared in its module: the line and column of
its declaration and 0, or, for one the compiler derived from a declaration
(such as the action registering the documentation of a [builtin_initialize]),
the position of that declaration and 1. -/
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

/-- Whether a module has declarations made with [initialize] or
[builtin_initialize]. -/
def hasInitialisers (env : Environment) (modIdx : ModuleIdx) : Bool :=
  !(builtinInitAttr.ext.getModuleEntries env modIdx).isEmpty
    || !(regularInitAttr.ext.getModuleEntries env modIdx).isEmpty

/-- The last macro scope of a name, or 0. Macro scopes are numbered in the
order in which a module is elaborated, and [initialize] gives one to the
action that it declares. -/
def lastMacroScope (n : Name) : Nat :=
  if n.hasMacroScopes then (extractMacroScopes n).scopes.foldl max 0 else 0

/-- What [initialize] and [builtin_initialize] declare in a module, in the
order in which Lean runs them, which is the order of declaration: constants,
and actions run only for their effects (marked [true]). An action (with no
constant) marked [meta] is left out: Lean runs it to compile the modules
that import this one, and, as for a module imported with [meta import] (see
[initImports]), the program that Lean makes of a module under [module] does
not run it. A constant that a [meta] [initialize] declares is kept, since
code of the unit may use it: the program computes it, where Lean's does not
(a difference that the documentation lists).

Lean records the declarations of each of the two kinds in order, and that is
what is used; source positions would not do, since several declarations can
come from one line or from one use of a macro. Positions are only used to
interleave the two kinds when a module has both, and at one position, the
macro scopes of the actions: one use of a macro can declare both kinds. -/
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

/-- The modules with initialisers that a module imports, in the order of the
imports, which is the order in which Lean initialises them. An imported module
without initialisers stands for what this function gives for it; so every
module whose initialisers Lean runs before those of [modIdx] is listed, or is
found from one that is listed.

A module imported with [meta import] is left out: the program that Lean
makes of a module (under [module]) initialises it only if it is also imported
at run time. (Lean also initialises it when the program's own module is not
under [module], which a unit cannot depend on.) -/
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

/-- The source range of a declaration as [(loc FILE LINE COL END_LINE END_COL)]
(lines from 1, columns from 0), or [(noloc)]. A declaration made by the
compiler, such as [f._lam_0], [f._boxed] or [f._at_.g.spec_0], gets the range
of the declaration it was derived from: the longest prefix of its name that
has one. -/
partial def declLoc (n : Name) : CoreM String := do
  match ← declRange? n with
  | some (file, r) =>
    return s!"(loc {quote file} {r.pos.line} {r.pos.column} \
      {r.endPos.line} {r.endPos.column})"
  | none => return "(noloc)"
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

/-- Runs [act], which exports the declaration [n] of the module [modName], or
what is derived from it, adding to its errors which declaration that is and
where it is declared. -/
def inDecl (modName n : Name) (act : CoreM α) : CoreM α := do
  try act catch e =>
    let place ← match ← declLoc.declRange? n with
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

/-- The functions that the OxCaml runtime ([Lean_runtime]) defines under a
name that a Lean declaration of Lean's libraries is exported under
([@[export name]]): for these the runtime is used and not the Lean
declaration. A name missing here only means that the Lean declaration is
used. [check_runtime_exports] in tests/lcnf/run_driver_checks.sh checks that
this is the list. -/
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

/-- The Lean declaration exported under a name with [@[export name]], if
there is exactly one among the modules loaded. -/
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

/-- The modules that a module imports, directly or not, and the module. -/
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

/-- The Lean declaration to call in place of a declaration that is
[@[extern "name"]], when [name] is not a function of the runtime but what a
Lean declaration is exported as with [@[export name]] (Lean's way of declaring
a function before the module that defines it).

Only when the two have parameters and results of the same types, and when the
Lean declaration belongs to the module being exported or to one of [imported]
(the modules it imports, directly or not): units cannot depend on each other
in a cycle, so a unit cannot call a declaration of a module that comes after
it. In the other cases the declaration stays an external function. -/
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

/-- [target] is the Lean declaration to call, for an external function that
stands for one (see [exportTarget?]). [isClosed] says that the declaration is
a closed term moved out of another declaration: a constant without effects,
which is only computed if it is used. -/
def decl (isRoot : Bool) (d : Decl .impure) (target : Option Name := none)
    (isClosed : Bool := false) : M String := do
  let init ← if d.params.isEmpty then initFn? d.name else pure none
  let body ←
    match init, d.value, target with
    | some f, _, _ => pure s!"(init {qname f})"
    | none, .code c, _ =>
      let head := if isClosed then "(once\n" else "(code\n"
      pure ((← code c).appendTo head ++ ")")
    | none, .extern _, some target =>
      let xs ← args (d.params.map fun p => .fvar p.fvarId)
      let result ← mkFreshFVarId
      let bound ← binder result (.num `_x 1) d.type
      pure s!"(code\n(let {bound} (fap {qname target}{xs})\n\
        (ret {← fv result})))"
    | none, .extern data, none => pure (externName data)
  return s!"(decl {qname d.name} {if isRoot then "root" else "dep"} \
    ({← params d.params}) {tyStr d.type} {← declLoc d.name} \
    {inlineAttrStr d.inlineAttr?}\n{body})\n"

/-- Whether a name is one that Lean's [explicitBoxing] pass gives to a
declaration it makes to hold a constant scalar in a box. A program may give
such a name to a declaration of its own: see [lower]. -/
def isBoxedConstantName (n : Name) : Bool :=
  match n.eraseMacroScopes with
  | .str _ s => s.startsWith "_boxed_const_"
  | _ => false

/-- [n.stem], or failing that the first of [n.stem_1], [n.stem_2] and so on,
that is not [taken]: a name for what the exporter makes for the declaration
[n], which nothing else has. As for the names that the compiler derives, the
new component comes before the macro scopes of a hygienic name. -/
def freshUnder (taken : Name → Bool) (n : Name) (stem : String) : Name :=
  Id.run do
    let mut name := n ++ Name.mkSimple stem
    let mut i := 0
    while taken name do
      i := i + 1
      name := n ++ Name.mkSimple s!"{stem}_{i}"
    return name

/-- The names that the declarations loaded are under, of those that end as the
name does under which the closed terms of a declaration are made (see
[lower]): [_once], or [_once_] and something. A program may declare
[f._once._closed_0] itself; the closed terms of [f] are then made under
another name. -/
def onceBases : ExportM NameSet := do
  if let some bases := (← get).onceBases then return bases
  let rec add (n : Name) (bases : NameSet) : NameSet :=
    match n with
    | .str p s =>
      let bases := add p bases
      if s == "_once" || s.startsWith "_once_" then bases.insert n else bases
    | .num p _ => add p bases
    | .anonymous => bases
  let bases := (← getEnv).constants.fold (fun bases n _ => add n bases) {}
  modify fun s => { s with onceBases := some bases }
  return bases

/-- The constant that stands for the result of an [initialize] action: named
after the action, as nothing that is declared is. -/
def runName (env : Environment) (action : Name) : Name :=
  freshUnder env.contains action "_run"

/-- Lowers one mono declaration; may yield auxiliary declarations too. Also
returns the names of those among the declarations returned that are constants
without effects, only computed if they are used: the closed terms that Lean's
[extractClosed] pass moved out of the declaration, and the constant scalars
that its [explicitBoxing] pass put in boxes. The closed terms are those that
the pass returns; the boxed constants are the declarations that
[explicitBoxing] adds (it adds no others but boxed versions, [f._boxed])
whose names start with [_boxed_const_]. So a declaration of the program
with such a name is not taken for one.

The closed terms of [d] are named [base._closed_N], where [base] is
[d._once] unless something is declared under that name (see [onceBases]):
Lean stored its own closed terms with the code of the mono phase, as
[d._closed_N], and what is stored for such a name need not be the term that
gets that number here. -/
def lower (d : Decl .pure) (base : Name) :
    M (Array (Decl .impure) × NameSet) := do
  let extract : CompilerM (Array (Decl .pure) × Decl .pure) := do
    -- The declaration was loaded with the variable identifiers it was compiled
    -- with, which the ones made by the passes below could clash with.
    let d ← d.internalize
    -- A constant is computed once in any case, when the module is
    -- initialised: moving its closed terms out would only add work then.
    -- Likewise for [main], which runs once: its closed terms would only stay
    -- alive, and some programs build large ones there.
    if d.params.isEmpty || d.name == `main then return (#[], d)
    -- Lean leaves in place the calls of functions defined together with [d],
    -- of which only [d] is known here. A call of another one is moved out,
    -- which changes nothing but when it is computed.
    let context := { baseName := base, sccDecls := #[d] }
    let (d, state) ← (ExtractClosed.visitDecl d).run context |>.run {}
    -- As [Decl.extractClosed] does.
    let d ← if state.decls.isEmpty then pure d else d.elimDeadVars
    return (state.decls, d)
  let (closed, d) ← extract.run (phase := .mono)
  for d in closed.push d do
    if let .code c := d.value then
      let types :=
        d.params.foldl (fun types p => types.insert p.fvarId p.type) {}
      let result ← collect types {} c
      if let (some v, true) := (result, d.params.isEmpty) then
        modify fun s => { s with knownConsts := s.knownConsts.insert d.name v }
  let act : CompilerM (Array (Decl .impure) × NameSet) := do
    let ds ← withPhase .mono (toImpure.run (closed.push d))
    -- Callers decide whether to use the [_boxed] version of a declaration from
    -- its stored signature, which records borrowed parameters; make the
    -- declaration agree, so that the same boxed versions get generated here.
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
  return (ds, closed.foldl (fun names d => names.insert d.name) once)

/-- Whether the program declares the name. What the compiler derives from a
declaration, such as its boxed version or its closed terms, has code but is
no constant of the environment. -/
def isDeclared (env : Environment) (n : Name) : Bool := env.contains n

/-- The declaration that a [_boxed] version is of, or the declaration. A
declaration that the program itself names [f._boxed] is no boxed version. -/
def baseName (env : Environment) (n : Name) : Name :=
  match n with
  | .str p "_boxed" => if isDeclared env n then n else p
  | _ => n

/-- The unit that provides a declaration, when it is not compiled with the
current module. -/
def importedFrom? (current : ModuleIdx) (n : Name) : CoreM (Option String) := do
  let env ← getEnv
  let some idx := env.getModuleIdxFor? n | return none
  if idx == current then return none
  let some modName := env.header.moduleNames[idx]? | return none
  -- A function of the runtime is called directly from every unit. A constant
  -- that an [initialize] action computes also has no code, but belongs to its
  -- module.
  let base := baseName env n
  if let some d ← getMonoDecl? base then
    if d.value matches .extern .. && (← initFn? base).isNone then return none
  return some (unitName modName)

/-- A reference to a declaration compiled in another unit. -/
def importDecl (n : Name) (unit : String) : M (Option String) := do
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
  let mut ps := ""
  for p in sig.params do
    ps := ps ++ s!"({← binder p.fvarId p.binderName (boxedType p.type)})"
  return some s!"(decl {qname n} dep ({ps}) {tyStr (boxedType sig.type)} \
    (noloc) default\n(import {quote unit}))\n"

/-- Whether a declaration is a closed term that Lean's [extractClosed] pass
moved out of a declaration when the module was compiled, into a constant
computed when it is first used. Lean stores these with the code of the mono
phase, but the code stored for the declaration they come from is from before
that pass, so nothing refers to them: they are not exported, and [lower] runs
the pass again. A declaration of the program with such a name is none.

The compiler adds the suffix of a declaration it derives from a hygienic one,
such as the action of an [initialize], before the macro scopes of the name. -/
def isClosedTerm (env : Environment) (n : Name) : Bool :=
  !isDeclared env n
    && match n.eraseMacroScopes with
      | .str _ s =>
        s.startsWith "_closed_" && (s.drop 8).all Char.isDigit && s.length > 8
      | _ => false

/-- Exports one module. Returns the modules that its unit depends on: first
those to be initialised before it (see [initImports]), in that order, then the
others that it refers to. -/
def exportModule (modName : Name) (out : System.FilePath) :
    ExportM (Array Name) := do
  -- Auxiliary declarations made while lowering are shared by content; those
  -- made for another module are not available to this one.
  modifyEnv fun env => auxDeclCacheExt.toEnvExtension.setState env ([], {})
  -- Likewise for closed terms, which are shared by content too.
  modifyEnv fun env => closedTermCacheExt.setState env {}
  let env ← getEnv
  let some modIdx := env.getModuleIdx? modName
    | throwError "module {modName} is not loaded; check that {modName}.olean \
      is in LEAN_PATH"
  let (roots, mliState) ← selectRoots modIdx
  let types : NameMap Root :=
    roots.foldl (fun m root => m.insert root.decl root) {}
  let h ← IO.FS.Handle.mk out .write
  h.putStrLn s!"(lcnf 8 {display modName})"
  let initialisers ← initialisers modIdx
  let actions := initialisers.filterMap fun (n, isAction) =>
    if isAction then some n else none
  -- Every declaration of the module is compiled, since other modules may
  -- refer to any of them.
  let own := (monoExt.getModuleIREntries env modIdx
      ++ monoExt.getModuleEntries env modIdx).map
    (·.name) |>.filter (!isClosedTerm env ·)
  let mut vals := #[]
  let mut entry : Option String := none
  let mut todo := own.reverse ++ actions.reverse ++ roots.reverse.map (·.decl)
  let mut done : NameSet := {}
  let mut used : NameSet := {}
  let mut inductives : NameSet := {}
  let mut knownConsts : NameMap Known := {}
  let mut imported : Option (Std.HashSet Nat) := none
  let onceBases ← onceBases
  while !todo.isEmpty do
    let n := todo.back!
    todo := todo.pop
    if done.contains n then continue
    if let some unit ← importedFrom? modIdx n then
      if let some idx := env.getModuleIdxFor? n then
        used := used.insert env.header.moduleNames[idx]!
      done := done.insert n
      match ← (importDecl n unit).run' {} with
      | some s => h.putStr s
      | none => h.putStrLn s!"(missing {qname n})"
      continue
    let n := baseName env n
    if done.contains n then continue
    done := done.insert n
    match ← getMonoDecl? n with
    | some d =>
      let base :=
        freshUnder (onceBases.contains ·.eraseMacroScopes) d.name "_once"
      let ((ds, once), state) ← inDecl modName d.name <|
        (lower d base).run { inductives, knownConsts }
      let mut state := state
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
        h.putStr s
        if let some root := root then
          let ty := valTy root.ty d'
          vals := vals.push (root.name, ty)
          if root.name == `main then entry := some (entryPoint ty)
        match ← if d'.params.isEmpty then initFn? d'.name else pure none with
        | some f => todo := todo.push f
        | none =>
          match d'.value, target with
          | .code c, _ => todo := todo ++ deps c #[]
          | .extern .., some f => todo := todo.push f
          | .extern .., none => pure ()
      inductives := state.inductives
      knownConsts := state.knownConsts
    | none => h.putStrLn s!"(missing {qname n})"
  -- An action is presented as a constant holding its (unit) result.
  for n in actions do
    h.putStrLn s!"(decl {qname (runName env n)} dep () \"tobj\" \
      {← declLoc n} default\n(init {qname n}))"
  let order := initialisers.map fun (n, isAction) =>
    qname (if isAction then runName env n else n)
  for typeName in inductives.toArray.qsort Name.lt do
    h.putStr (← try inductiveDecl typeName catch e =>
      throwError "module {modName}: {e.toMessageData}")
  h.putStrLn s!"(init-order {" ".intercalate order.toList})"
  h.flush
  writeMli modName (out.withExtension "mli") mliState vals
  -- The driver goes by this file, and by nothing else, to run [main]; it
  -- says [none] for a module that does not declare [main].
  IO.FS.writeFile (out.withExtension "main") (entry.getD "none" ++ "\n")
  for idx in mliState.foreignModules do
    used := used.insert env.header.moduleNames[idx]!
  let first := (← initImports modIdx).map fun idx =>
    env.header.moduleNames[idx]!
  return first ++ used.toArray.filter (!first.contains ·)

/-- Units that the generated code and interfaces refer to, or that every
OxCaml program contains. -/
def reservedUnits : List String :=
  ["Obj", "Stdlib", "Std_exit", "Unix", "UnixLabels"]

/-- Fails if the unit of a module cannot be compiled or linked: its name is
not the name of an OxCaml module, or it is the name of a unit of OxCaml's
libraries or of the Lean runtime ([Lean_types], [Lean_runtime], ...). -/
def checkUnitName (modName : Name) : CoreM Unit := do
  let unit := unitName modName
  let isIdent := unit.front.isUpper && unit.front.toNat < 128
    && unit.all fun c =>
      (c.isAlphanum && c.toNat < 128) || c == '_' || c == '\''
  if !isIdent then
    throwError "module {modName} maps to the OxCaml unit {unit}; expected \
      an ASCII letter, then letters, digits, underscores or apostrophes: \
      rename the module"
  let isRuntime := unit.startsWith "Lean_" && !unit.startsWith "Lean__"
  if reservedUnits.contains unit || unit.startsWith "Stdlib__" || isRuntime
      || unit.startsWith "Camlinternal" then
    throwError "module {modName} maps to the OxCaml unit {unit}, a name \
      reserved for OxCaml's libraries and the Lean runtime (Stdlib, Unix, \
      Lean_..., ...): rename the module"

structure ClosureState where
  /-- The modules visited, by the names of their units in lower case (files
  whose names differ only in case can be one file). -/
  units : Std.HashMap String Name := {}
  /-- The units whose dependencies have all been visited, in that order. -/
  order : Array String := #[]

/-- Exports the given modules and every module their units depend on,
transitively, into a directory, as [UNIT.lcnf] and [UNIT.mli]; a module is
skipped when [UNIT.deps], which lists the modules its unit depends on (as
[exportModule] returns them), is already there. Returns the units needed, in
an order in which they can be compiled and linked; the modules that have
initialisers are in the order in which Lean initialises them. -/
partial def exportClosure (dir : System.FilePath) (roots : List Name) :
    ExportM (Array String) := do
  let rec visit (m : Name) : StateT ClosureState ExportM Unit := do
    let unit := unitName m
    match (← get).units[unit.toLower]? with
    | some m' =>
      if m' == m then return
      throwError "modules {m'} (unit {unitName m'}) and {m} (unit {unit}) \
        would have files of the same name on a file system that does not \
        tell upper case from lower case: rename one of them"
    | none => pure ()
    checkUnitName m
    modify fun s => { s with units := s.units.insert unit.toLower m }
    let deps := dir / s!"{unit}.deps"
    let used ←
      if ← deps.pathExists then
        pure ((← IO.FS.lines deps).map String.toName)
      else
        let used ← exportModule m (dir / s!"{unit}.lcnf")
        IO.FS.writeFile deps
          ("\n".intercalate (used.map toString).toList ++ "\n")
        pure used
    for d in used do
      if !d.isAnonymous then visit d
    modify fun s => { s with order := s.order.push unit }
  let ((), state) ← (roots.forM visit).run {}
  return state.order

/-- The modules that a module imports at run time, directly or not, and the
module, added to [seen]: not those imported with [meta import], which Lean
needs only to compile the modules that import them (see [initImports]). -/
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
or not, in the order of their names. -/
def withImports (modNames : List Name) : CoreM (List Name) := do
  let env ← getEnv
  let mut indices : Std.HashSet Nat := {}
  for m in modNames do
    match env.getModuleIdx? m with
    | some idx => indices := runtimeImports env idx.toNat indices
    | none => throwError "module {m} is not loaded"
  let names := indices.toList.filterMap fun i => env.header.moduleNames[i]?
  return (names.toArray.qsort Name.lt).toList

/-- Exports one module into [out], with [UNIT.deps] beside it, whatever is
already on disk. Every other module that it imports at run time or needs must
have been exported, which its [UNIT.deps] in [library] or in one of [known]
shows, and in only one of them: Lean and OxCaml could each take another
copy. The imports are checked as the header names them, since a use that is
optimised away leaves no trace in what the module needs. -/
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
  -- A directory named twice, or by two paths, is one directory.
  let mut dirs : Array System.FilePath := #[]
  let mut seen : Std.HashSet String := {}
  for dir in library :: known do
    let real ← try (·.toString) <$> IO.FS.realPath dir
      catch _ => pure dir.toString
    unless seen.contains real do
      seen := seen.insert real
      dirs := dirs.push dir
  let mut checked : Std.HashSet Name := {}
  for d in imports ++ used do
    if d.isAnonymous || checked.contains d then continue
    checked := checked.insert d
    let unit := unitName d
    let found ← dirs.toList.filterM fun dir =>
      (dir / s!"{unit}.deps").pathExists
    match found with
    | [_] => continue
    | first :: second :: _ =>
      throwError "module {m} imports or needs the module {d}, which is \
        compiled in both {first} and {second} ({unit}.deps is in both): Lean \
        and OxCaml could each take another of them. Keep only one."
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
  IO.FS.writeFile (out.withExtension "deps")
    ("\n".intercalate (used.map toString).toList ++ "\n")

end LcnfExport

/-- What to export, and where: see the usage at the top. -/
inductive Mode where
  | single (out : String)
  | closure (dir : String) (imports : Bool)
  | only (out library : String) (known : List String)

/-- The [--known DIR] options, then the module. -/
def parseKnown : List String → Option (List String × String)
  | "--known" :: dir :: rest =>
    (parseKnown rest).map fun (known, m) => (dir :: known, m)
  | [m] => some ([], m)
  | _ => none

unsafe def main (args : List String) : IO UInt32 := do
  let parsed : Option (Mode × List String) :=
    match args with
    | "--closure" :: dir :: "--imports" :: mods@(_ :: _) =>
      some (.closure dir true, mods)
    | "--closure" :: dir :: mods@(m :: _) =>
      if m == "--imports" then none else some (.closure dir false, mods)
    | "--only" :: out :: "--library" :: library :: rest =>
      (parseKnown rest).map fun (known, m) => (.only out library known, [m])
    | "--closure" :: _ | "--only" :: _ => none
    | [modName, out] => some (.single out, [modName])
    | _ => none
  let some (mode, modNames) := parsed
    | IO.eprintln s!"LcnfExport: expected MODULE OUTPUT.lcnf, \
        --closure DIR [--imports] MODULE [MODULE ...] or --only OUTPUT.lcnf \
        --library DIR [--known DIR]... MODULE; got {" ".intercalate args}"
      return 1
  let modNames := modNames.map String.toName
  let imports := modNames.toArray.map fun m => { module := m : Import }
  let env? ←
    try
      -- No initialiser is run: the export must not run code that compiling
      -- the module with Lean would not (under [module], Lean does not even
      -- run those of the modules imported for run time). The state of the
      -- environment extensions of Lean is built from the imported entries
      -- as [importModules (loadExts := true)] builds it, but for running
      -- the [init] declarations; those that imported modules declare are
      -- not registered, and the export reads none of them. Nor is the state
      -- of the pass manager built: that would run the installers of compiler
      -- passes ([@[cpass]]), code of the user's modules, whose passes are
      -- then not applied.
      initSearchPath (← findSysroot)
      let mut env ← importModules (imports.push { module := `Lean }) {}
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
    | .closure dir imports => do
      let roots ←
        if imports then LcnfExport.withImports modNames else pure modNames
      let order ← LcnfExport.exportClosure dir roots
      IO.FS.writeFile (System.FilePath.mk dir / "ORDER")
        ("\n".intercalate order.toList ++ "\n")
    | .only out library known =>
      LcnfExport.exportOnly out library (known.map System.FilePath.mk)
        modNames.head!
    | .single out => do
      let _ ← LcnfExport.exportModule modNames.head! out
  let stage :=
    match mode with
    | .closure dir _ => s!"while exporting into {dir}"
    | .only out .. | .single out =>
      s!"while exporting {modNames.head!} into {out}"
  match ← ((act.run' {}).run ctx { env }).toBaseIO with
  | .ok _ => return 0
  | .error e =>
    IO.eprintln s!"LcnfExport: {stage}: {← e.toMessageData.toString}"
    return 1
