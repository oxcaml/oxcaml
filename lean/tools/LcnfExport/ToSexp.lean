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
import LcnfExport.Basic
import Lean

/-!
The lowered code, the declarations and the table of inductive types as
S-expressions.
-/

open Lean Compiler LCNF
open LcnfInterface

namespace LcnfExport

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

/-- The inductive type of a constructor. -/
def ctorType? (ctorName : Name) : CoreM (Option Name) := do
  let some (.ctorInfo info) := (← getEnv).find? ctorName | return none
  return some info.induct

/-- Whether `i` describes an object that holds the fields that do not fit
into an object of a constructor. Lean names such an object after the
constructor, with the component `spill` (see `spillCtorInfo`). A type can
have a constructor of that name. -/
def isSpill (i : CtorInfo) : CoreM Bool := do
  let .str parent "spill" := i.name | return false
  if (← ctorType? parent).isNone then return false
  let layout ← getCtorLayout parent
  return i == spillCtorInfo parent i.size
    && layout.fieldInfo.any (· matches .spilled ..)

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
    -- The value is that of the constructor of this name, or an object that
    -- holds fields of the constructor before the last component of the
    -- name. The information `i` must be that of exactly one of the two.
    let spill ← isSpill i
    let typeName? ← ctorType? i.name
    let isCtor ← match typeName? with
      | some _ => pure ((← getCtorLayout i.name).ctorInfo == i)
      | none => pure false
    match isCtor, spill with
    | true, false =>
      if let some typeName := typeName? then mention typeName
      return .form "mk" (#[.name i.name] ++ (← args xs))
    | false, true => return .form "object" (#[.num i.cidx] ++ (← args xs))
    | true, true =>
      throwError "{i.name} is both a constructor and the name that Lean \
        gives to the object that holds the fields that do not fit into an \
        object of {i.name.getPrefix}, and the two have the same layout: \
        rename the constructor"
    | false, false =>
      throwError "the code builds a value of the constructor {i.name} with \
        a layout that is not the layout of that constructor"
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

/-- Rejects a use of `getObjTagNat` for which the mono code records no type
(see `collect`). The rerun gives a type to every call of the function with
its two arguments, or the declaration is rejected before it is lowered (see
`withIndexTypes`). -/
def untypedCtorIdx : M α :=
  throwError "cannot compile a constructor index: this use of \
    [getObjTagNat] has no type. Only a call of [getObjTagNat] with its two \
    arguments, in a declaration that Lean's compiler stored, is given one."

/-- Rejects a use of `getObjTagNat` as a function, without the value whose
constructor index it computes. The rerun rejects a declaration with such a
use (see `IndexType.function` in Rerun.lean). A closed term that Lean moved
out of the declaration is lowered before it, so the message is given here
too. -/
def tagAsFunction : M α :=
  throwError "cannot compile a constructor index: the code uses \
    getObjTagNat as a function, without the value whose constructor index \
    it computes, so the index has no type"

/-- The code that binds the variable of `d` to the constructor index of the
variable `x`, whose type is the inductive type `typeName`, and continues
with `rest`. Lean computes the index with `getObjTagNat`, which reads the tag
of the object. OxCaml does not number the constructors of a type as Lean
does, so the index is computed by a match on `x`, with one alternative for
each constructor. Each alternative jumps with the index of its constructor
to a join point that holds `rest`. No value has a type without constructors:
the match then has no alternative, and the translator makes the program fail
there.

The match is at the type whose constructors built the value. For a type with
computed fields this is not `typeName`: Lean builds its values with the
constructors of `typeName._impl`, which hold the computed fields, and
rewrites every match to that type (`Code.toMono`). A constructor may be an
object in one type and not in the other, so a match at `typeName` would take
one constructor for another. The constructors of the two types correspond in
order, and have the same indices. -/
def ctorIndex (typeName : Name) (x : FVarId) (d : LetDecl .impure)
    (rest : M Sexp) : M Sexp := do
  let env ← getEnv
  let some (.inductInfo info) := env.find? typeName
    | throwError "cannot compile a constructor index: {typeName} is not an \
        inductive type"
  let computed := hasComputedFields env typeName
  let matched := if computed then typeName ++ `_impl else typeName
  if computed && !(env.find? matched matches some (.inductInfo _)) then
    throwError "cannot compile a constructor index of {typeName}: its \
      matches are implemented by other code, and it has no type \
      {matched} whose constructors build its values"
  mention matched
  if info.ctors.isEmpty then
    return .form "cases" #[← fv x, .name matched]
  let bound ← binder d.fvarId d.binderName d.type
  let j ← fv (← mkFreshFVarId)
  let rest ← rest
  let mut alts := #[]
  for c in info.ctors do
    let some (.ctorInfo ctor) := env.find? c
      | throwError "cannot compile a constructor index: {c} is not a \
          constructor"
    let built := if computed then c ++ `_impl else c
    let some (.ctorInfo builtCtor) := env.find? built
      | throwError "cannot compile a constructor index of {typeName}: \
          {built} is not a constructor"
    if builtCtor.induct != matched || builtCtor.cidx != ctor.cidx then
      throwError "cannot compile a constructor index of {typeName}: \
        {built} is not the constructor of {matched} that corresponds to {c}"
    let index ← binder (← mkFreshFVarId) d.binderName d.type
    let jump := Sexp.form "jmp" #[j, index[0]!]
    alts := alts.push <| .form "alt"
      #[.name built,
        .block (#[.atom "let"] ++ index ++ #[lit (.nat ctor.cidx)]) #[jump]]
  return .block #[.atom "jp", j, .packed #[.list bound]]
    #[rest, .block #[.atom "cases", ← fv x, .name matched] alts]

/-- Variables are numbered in the order in which this function encounters
them, which is not always the order in which they are printed. -/
partial def code : Code .impure → M Sexp
  | .let d k => do
    match (← get).ctorIdxTypes[d.fvarId]?, d.value with
    | some typeName, .fap f #[_, .fvar x] _ =>
      -- The type was recorded for a call of the primitive.
      if f != ``getObjTagNat then untypedCtorIdx
      -- A value of a type of the runtime is not built by the constructors
      -- of that type, and the tag of its object is not the one that Lean
      -- gives it. Lean does not compile the constructor index of such a
      -- type to `getObjTagNat`, so the program calls the function itself.
      if isRuntimeBuiltinType typeName then
        throwError "cannot compile a constructor index of a value of type \
          {typeName}, which the runtime represents in its own way: the tag \
          of its object is not the one that Lean's [getObjTagNat] returns"
      return ← ctorIndex typeName x d (code k)
    -- A value that is not a call with the two arguments of `getObjTagNat`,
    -- such as a partial application, computes the index of no known type.
    | some _, _ => untypedCtorIdx
    | none, _ => pure ()
    let v ← value d.value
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
    -- A match whose only alternative is a default is the code of that
    -- alternative. No program is known in which Lean leaves such a match;
    -- the driver check `default_only_match` calls this function with one.
    -- No constructor names the type of such a match, and the
    -- variable matched on need not be that of the match in the mono code,
    -- so the type is not looked up from there.
    if c.alts.size == 1 then
      if let .default k := c.alts[0]! then return ← code k
    -- The type matched on is that of the constructor of any alternative.
    let fromAlts ← c.alts.findSomeM? fun a => do
      match a with
      | .ctorAlt i _ _ => ctorType? i.name
      | _ => return none
    let type ←
      match fromAlts with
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

/-- Whether `p` holds for a binding of the code. -/
partial def anyLet (p : LetDecl .impure → Bool) : Code .impure → Bool
  | .let d k => p d || anyLet p k
  | .jp d k => anyLet p d.value || anyLet p k
  | .cases cs =>
    cs.alts.any fun a =>
      match a with
      | .ctorAlt _ k _ | .default k => anyLet p k
  | .uset _ _ _ k _ | .sset _ _ _ _ _ k _ => anyLet p k
  | _ => false

/-- Whether the code uses `getObjTagNat` as a function: a partial
application of the primitive, or any use of its boxed version, which Lean's
`explicitBoxing` pass gives to such an application. -/
def usesTagAsFunction : Code .impure → Bool :=
  anyLet fun d =>
    match d.value with
    | .pap f _ _ => f == ``getObjTagNat || f == .str ``getObjTagNat "_boxed"
    | .fap f _ _ => f == .str ``getObjTagNat "_boxed"
    | _ => false

/-- Whether the code calls `getObjTagNat` where `collect` recorded no type
for the result. `collect` examines every declaration that has code in the
mono phase. The only call that it does not examine is that of the boxed
version of the primitive, which Lean creates when it lowers the declaration
(see `decl`). -/
def hasUntypedTag (types : Std.HashMap FVarId Name) : Code .impure → Bool :=
  anyLet fun d =>
    match d.value with
    | .fap f _ _ => f == ``getObjTagNat && !types.contains d.fvarId
    | _ => false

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

/-- Whether a module is one of Lean's own libraries, that is, whether Lean
finds it in the library directory of the toolchain. `initSearchPath` puts
that directory last in the search path. -/
def inLeanLibrary (modName : Name) : IO Bool := do
  let some libDir := (← searchPathRef.get).getLast? | return false
  return (← findOLean modName) == modToFilePath libDir modName "olean"

/-- The body of a declaration with `@[extern]`. `lean` indicates that a
module of Lean's own libraries declares it. The function is then a primitive
of Lean's runtime, whatever its name. -/
def externName (d : ExternAttrData) (lean : Bool) : Sexp :=
  match getExternEntryFor d `c with
  | some (.standard _ fn) =>
    .form "extern" (if lean then #[.str fn, .atom "lean"] else #[.str fn])
  | some (.inline _ pat) => .form "extern-inline" #[.str pat]
  | _ => .form "extern-opaque"

/-- The source file of a module, relative to the root of its package. -/
def moduleFile (modName : Name) : String :=
  let parts := modName.components.map (·.toString (escape := false))
  "/".intercalate parts ++ ".lean"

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

/-- Whether a parameter is passed to a C function. The C code that Lean
writes for a call of an external function passes neither the arguments that
are erased, such as proofs, nor those of the type of the state of `IO`. -/
def isPassed (p : Param .impure) : Bool :=
  !(p.type.isVoid || p.type.isErased)

/-- The arguments with which the external declaration `d` calls the Lean
declaration `target` that replaces it (see `exportTarget?`). The parameters
of the two that are passed to a C function correspond, in order. Each other
parameter of `target` receives the parameter of `d` at the same place among
them if there is one of that type, and an erased value otherwise. -/
def targetArgs (d : Decl .impure) (target : Name) : M (Array Sexp) := do
  let some sig ← getImpureSignature? target
    | throwError "Lean stored no signature for {target}, which is exported \
        under the name of the external function of {d.name}"
  let mut xs := #[]
  let mut rest := d.params.toList
  for p in sig.params do
    if isPassed p then rest := rest.dropWhile (!isPassed ·)
    match rest with
    | q :: later =>
      if isPassed p || (!isPassed q && q.type == p.type) then
        xs := xs.push (← fv q.fvarId)
        rest := later
      else xs := xs.push (.atom "erased")
    | [] => xs := xs.push (.atom "erased")
  return xs

/-- `target` is the Lean declaration to call for an external function that is
replaced by one (see `exportTarget?`). `isClosed` indicates that the
declaration is a constant without effects, which is only computed if it is
used: a closed term moved out of another declaration, or a constant scalar
that Lean's `explicitBoxing` pass boxed (see `lower`).

The body is what the C code that Lean writes for the module (`emitC`) runs
for the declaration. `emitC` decides this from the attributes of the final
environment and from the stored value, as follows.

- A constant with an initialiser (`[builtin_init f]` or `[init f]`, the
  first if it has both) and no external function: `emitC` writes no code for
  the declaration, whatever its stored value, and each use reads the result
  of the initialiser. The body is `(init f)`.
- A declaration with an external function (`[extern]`) and no initialiser:
  each use calls that function. The body names it, or calls the Lean
  declaration that is exported under its name (`target`). `lower` has
  rejected the declaration if its stored value is not that of the
  attribute.
- A declaration with both: `emitC` runs the initialiser, and each use calls
  the external function, so the result of the initialiser is not used.
  `lower` has rejected it. It has also rejected an action with `[init]` or
  `[builtin_init]` (and no function) that is external, for which the C code
  of Lean does not compile.
- Any other declaration with stored code runs that code. This includes an
  action with `[init]` or `[builtin_init]`: `exportModule` adds the constant
  that runs it at initialisation. `[export]` only gives the declaration a
  second name, by which an `[extern]` declaration finds it.

Lean stores no value for a declaration that is marked `[implemented_by]` in
its declaration, and compiles no code for it, so such a declaration does not
reach this function, and has no initialiser (see `initialisers`). -/
def decl (isRoot : Bool) (d : Decl .impure) (target : Option Name := none)
    (isClosed : Bool := false) : M Sexp := do
  let init ← if d.params.isEmpty then initFn? d.name else pure none
  let body ←
    match init, d.value, target with
    | some f, _, _ => pure (.form "init" #[.name f])
    | none, .code c, _ =>
      if d.name != .str ``getObjTagNat "_boxed" then
        if usesTagAsFunction c then tagAsFunction
        if hasUntypedTag (← get).ctorIdxTypes c then untypedCtorIdx
      pure (.block #[.atom (if isClosed then "once" else "code")] #[← code c])
    | none, .extern _, some target =>
      let xs ← targetArgs d target
      let result ← mkFreshFVarId
      let bound ← binder result (.num `_x 1) d.type
      let call := .form "fap" (#[.name target] ++ xs)
      let ret := .form "ret" #[← fv result]
      pure (.block #[.atom "code"] #[.block (#[.atom "let"] ++ bound ++ #[call])
        #[ret]])
    | none, .extern data, none =>
      let env ← getEnv
      let lean ← match env.getModuleIdxFor? d.name with
        | some idx => inLeanLibrary env.header.moduleNames[idx]!
        | none => pure false
      pure (externName data lean)
  let ps ← params d.params
  let loc ← declLoc d.name
  return .block #[.atom "decl", .name d.name,
      .atom (if isRoot then "root" else "dep"), ps, .type d.type, loc,
      .atom (inlineAttrStr d.inlineAttr?)]
    #[body]

end LcnfExport
