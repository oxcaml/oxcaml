import Lean
namespace Oxbow.Model

inductive PredefinedType : Type where
  | array
  | atomicLoc
  | bool
  | bytes
  | char
  | exn
  | extensionConstructor
  | float
  | int
  | int32
  | int64
  | lazyT
  | list
  | nativeint
  | option
  | orNull
  | string
  | unit

inductive ModulePath : Type where
  /--
  An imported dependency.
  Note that only its signature is accessible;
  its implementation is invisible for modularity.
  -/
  | compilationUnit (fullyQualifiedName : String)
  | inContext (deBruijn : Nat)
  | submodule (within : ModulePath) (index : Nat)

inductive IntegralWidth : Type where
  | int
  | int8
  | int16
  | int32
  | int64
  | nativeint
  | untaggedInt
  | untaggedInt8
  | untaggedInt16
  | unboxedInt32
  | unboxedInt64
  | unboxedNativeint

inductive UnaryScalarOperation : Type where
  | byteSwap
  | negate
  | bitwiseNot
  | predecessor
  | successor

inductive Signedness : Type where
  | signed
  | unsigned

inductive IntegralBinaryScalarOperation : Type where
  | add
  | bitwiseAnd
  | divide (isSafe : Bool) (signedness : Signedness)
  | modulo (isSafe : Bool) (signedness : Signedness)
  | multiply
  | bitwiseOr
  | subtract
  | bitwiseXor

inductive ShiftOperation : Type where
  | arithmeticShiftRight
  | logicalShiftLeft
  | logicalShiftRight

inductive IntegerComparison : Type where
  | equal
  | notEqual
  | lessThan
  | greaterThan
  | lessEqual
  | greaterEqual
  | unsignedLessThan
  | unsignedGreaterThan
  | unsignedLessEqual
  | unsignedGreaterEqual

inductive BinaryScalarOperation : Type where
  | integral (integral : IntegralBinaryScalarOperation)
  | shift (shift : ShiftOperation)
  | integerComparison (integerComparison : IntegerComparison)
  | threeWayCompare (signedness : Signedness)

structure Immediate : Type where
  bitsAboveLsb : BitVec 63

inductive BlockKind : Type where
  | values
  | bytes
  | closure
  | custom
  | notYetSupported

@[simp]
def BlockKind.ofTag (tag : UInt8) : BlockKind :=
  if tag < 244 then .values else
  if tag = 255 then .custom else
  if tag > 250 then .bytes else
  if tag = 247 then .closure else
  .notYetSupported

inductive Mutability : Type where
  | immutable
  | mutable

inductive LazyBlockTag : Type where
  | lazy
  | forward

inductive CompileTimeConstant : Type where
  | bigEndian
  | wordSize
  | intSize
  | maxWosize
  | ostypeUnix
  | ostypeWin32
  | ostypeCygwin
  | backendType
  | archAmd64
  | archArm64

inductive Primitive : Type where
  | arrayGet (boundsChecked : Bool)
  | arrayLength
  | arraySet (boundsChecked : Bool)
  | atomicAddField
  | atomicCompareExchangeField
  | atomicCompareSetField
  | atomicExchangeField
  | atomicFetchAddField
  | atomicLandField
  | atomicLoadField
  | atomicLorField
  | atomicLxorField
  | atomicSetField
  | atomicSubField
  | bytesGet (boundsChecked : Bool)
  | bytesLength
  | bytesSet (boundsChecked : Bool)
  | cCall (name : String)
  | compileTimeConstant (constant : CompileTimeConstant)
  | getIdx
  | ignore
  | isInt
  | isOut
  | makeArray (mutability : Mutability)
  | makeBlock (mutability : Mutability) (nFields : Nat) (tag : UInt8)
  | makeLazyBlock (tag : LazyBlockTag)
  | mutableField (index : Nat)
  | not
  | physicalEquality
  | raise
  | setField (index : Nat)
  | setFieldComputed
  | setIdx
  | stringGet (boundsChecked : Bool)
  | stringLength

inductive CustomOperations : Type where
  | boxedInt32
  | boxedInt64
  | boxedNativeint

inductive Direction : Type where
  | upto
  | downto

mutual
  inductive Expr : Type where
    | apply (func : Expr) (arg : Expr)
    | assign (deBruijn : Nat) (value : Expr)
    | compilationUnit (fullyQualifiedName : String)
    | field (indexInto : Expr) (index : Nat)
    | forLoop (start : Expr) (stop : Expr) (direction : Direction) (body : Expr)
    | function (body : Expr)
    | letBinding (bound : Expr) (body : Expr)
    | letRec (bindings : List Expr) (body : Expr)
    | mutableLet (bound : Expr) (body : Expr)
    | mutableVar (deBruijn : Nat)
    | predefException (name : String)
    | primitive (primitive : Primitive)
    | scalarOperation (operation : ScalarOperation)
    | staticCatch (body : Expr) (nParams : Nat) (handler : Expr)
    | staticRaise (label : Nat) (args : List Expr)
    | stringSwitch
        (scrutinee : Expr)
        (cases : List StringSwitchCase)
        (default : Option Expr)
    | switch
        (scrutinee : Expr)
        (nImmediates : Nat)
        (nBlocks : Nat)
        (immediates : List ImmediateSwitchCase)
        (blocks : List BlockSwitchCase)
        (failAction : Option Expr)
    | tryWith (body : Expr) (handler : Expr)
    | val (value : Value)
    | var (deBruijn : Nat)
    | whileLoop (condition : Expr) (body : Expr)

  inductive Value : Type where
    | immediate (imm : Immediate)
    | indirection (ptr : Indirection)

  inductive Indirection : Type where
    | noMutableFields (block : Block)

  structure Block : Type where
    tag : UInt8
    contents : BlockContents (BlockKind.ofTag tag)

  inductive BlockContents : BlockKind → Type where
    | values (fields : List Value) : BlockContents .values
    | bytes (data : List UInt8) : BlockContents .bytes
    | closure (body : Expr) : BlockContents .closure
    | custom (operations : CustomOperations) (payload : BitVec 64)
        : BlockContents .custom

  inductive ScalarOperation : Type where
    | cast (source : IntegralWidth) (destination : IntegralWidth) (arg : Expr)
    | unary
        (width : IntegralWidth)
        (operation : UnaryScalarOperation)
        (arg : Expr)
    | binary
        (width : IntegralWidth)
        (operation : BinaryScalarOperation)
        (lhs : Expr)
        (rhs : Expr)

  structure ImmediateSwitchCase : Type where
    immediate : Immediate
    body : Expr

  structure BlockSwitchCase : Type where
    tag : UInt8
    body : Expr

  structure StringSwitchCase : Type where
    bytes : List UInt8
    body : Expr
end

@[simp]
def Value.valuesInBlock? : Value → Option (List Value)
  | .indirection (.noMutableFields { tag, contents }) =>
    match kind : BlockKind.ofTag tag with
    | .values =>
      let .values fields := kind ▸ contents
      .some fields
    | _ => .none
  | _ => .none

@[simp]
def Value.predicateOnValuesInBlock
    (predicate : List Value → Prop)
    (value : Value)
    : Prop :=
  match value.valuesInBlock? with
  | .some valuesInBlock => predicate valuesInBlock
  | .none => False

@[simp]
def Value.string (bytes : List UInt8) : Value :=
  .indirection (.noMutableFields { tag := 252, contents := .bytes bytes })

instance : Inhabited Value where
  default :=
    "This is the default `Value` from its `Inhabited Value` instance."
    |>.toUTF8
    |>.toList
    |> Value.string

mutual
  universe u
  variable (AbstractTypeConstructor : (arity : Nat) → Type u)

  inductive FunctorParameter : Type u where
    | generative
    | applicative (parameter : ModuleType)

  inductive ModuleType : Type u where
    | functor (parameter : FunctorParameter) (result : ModuleType)
    | signature
        (absent : List ModuleItemAbsentAtRuntime)
        (present : List ModuleItemPresentAtRuntime)

  inductive ModuleItemAbsentAtRuntime : Type u where
    | law (decl : LawDecl)
    | typeDecl (decl : TypeDecl)
    | erased

  inductive ModuleItemPresentAtRuntime : Type u where
    | mod (moduleType : ModuleType)
    | typeExtension
    | val (valType : ValType)

  structure TypeDecl : Type u where
    arity : Nat
    manifest : TypeManifest arity

  inductive TypeManifest : (arity : Nat) → Type u where
    | abstract {arity}
        (abstractType : AbstractTypeConstructor arity)
        : TypeManifest arity
    | manifest {arity} (definition : ValType) : TypeManifest arity

  inductive ValType : Type u where
    | arrow (domain : ValType) (codomain : ValType)
    | constr (constructor : TypeConstr) (args : List ValType)
    | firstClassModule (signature : ModuleType)
    | poly (body : ValType)
    | product (components : List ValType)
    | var (deBruijn : Nat)

  inductive TypeConstr : Type u where
    | inModule (within : ModulePath) (index : Nat)
    | predef (predef : PredefinedType)

  structure LawDecl : Type u where
    params : List ValType
    assumptions : List Expr
    conclusion : Expr
end

/-- Sentinel used to denote that abstract types are left undefined. -/
inductive Parametric (arity : Nat) : Type 0 where
  | parametric

mutual
  universe u
  variable (AbstractTypeConstructor : (arity : Nat) → Type u)

  @[simp]
  def ModuleType.parameterize
      : ModuleType AbstractTypeConstructor -> ModuleType Parametric
    | .signature absent present =>
      .signature
        (absent.map (·.parameterize))
        (present.map (·.parameterize))
    | .functor parameter result =>
      .functor parameter.parameterize result.parameterize

  @[simp]
  def FunctorParameter.parameterize
      : FunctorParameter AbstractTypeConstructor ->
        FunctorParameter Parametric
    | .generative => .generative
    | .applicative parameter => .applicative parameter.parameterize

  @[simp]
  def ModuleItemAbsentAtRuntime.parameterize
      : ModuleItemAbsentAtRuntime AbstractTypeConstructor ->
        ModuleItemAbsentAtRuntime Parametric
    | .law decl => .law decl.parameterize
    | .typeDecl decl => .typeDecl decl.parameterize
    | .erased => .erased

  @[simp]
  def LawDecl.parameterize
      : LawDecl AbstractTypeConstructor -> LawDecl Parametric
    | { params, assumptions, conclusion } =>
      { params := params.map (·.parameterize), assumptions, conclusion }

  @[simp]
  def ModuleItemPresentAtRuntime.parameterize
      : ModuleItemPresentAtRuntime AbstractTypeConstructor ->
      ModuleItemPresentAtRuntime Parametric
    | .typeExtension => .typeExtension
    | .mod moduleType => .mod moduleType.parameterize
    | .val valType => .val valType.parameterize

  @[simp]
  def TypeDecl.parameterize
      : TypeDecl AbstractTypeConstructor -> TypeDecl Parametric
    | { arity, manifest } => { arity, manifest := manifest.parameterize }

  @[simp]
  def TypeManifest.parameterize {arity}
      : TypeManifest AbstractTypeConstructor arity ->
        TypeManifest Parametric arity
    | .abstract _ => .abstract .parametric
    | .manifest definition => .manifest definition.parameterize

  @[simp]
  def ValType.parameterize
      : ValType AbstractTypeConstructor -> ValType Parametric
    | .arrow domain codomain => .arrow domain.parameterize codomain.parameterize
    | .constr c args => .constr c.parameterize (args.map (·.parameterize))
    | .firstClassModule signature => .firstClassModule signature.parameterize
    | .poly body => .poly body.parameterize
    | .product components => .product (components.map (·.parameterize))
    | .var deBruijn => .var deBruijn

  @[simp]
  def TypeConstr.parameterize
      : TypeConstr AbstractTypeConstructor -> TypeConstr Parametric
    | .inModule within index => .inModule within index
    | .predef predef => .predef predef
end

instance : Inhabited Expr where
  default :=
    .compilationUnit
      "This is the default `Expr` from its `Inhabited Expr` instance."

@[simp]
def Expr.substitute (replacement : Value) (deBruijn : Nat := 0) : Expr → Expr
  | .apply func arg =>
    .apply
      (func.substitute replacement deBruijn)
      (arg.substitute replacement deBruijn)
  | .assign index value =>
    .assign
      (if index < deBruijn then index else index - 1)
      (value.substitute replacement deBruijn)
  | .compilationUnit fullyQualifiedName => .compilationUnit fullyQualifiedName
  | .field indexInto index =>
    .field (indexInto.substitute replacement deBruijn) index
  | .forLoop start stop direction body =>
    .forLoop
      (start.substitute replacement deBruijn)
      (stop.substitute replacement deBruijn)
      direction
      (body.substitute replacement deBruijn.succ)
  | .function body => .function (body.substitute replacement deBruijn.succ)
  | .letBinding bound body =>
    .letBinding
      (bound.substitute replacement deBruijn)
      (body.substitute replacement deBruijn.succ)
  | .letRec bindings body =>
    .letRec
      (bindings.map (·.substitute replacement (deBruijn + bindings.length)))
      (body.substitute replacement (deBruijn + bindings.length))
  | .mutableLet bound body =>
    .mutableLet
      (bound.substitute replacement deBruijn)
      (body.substitute replacement deBruijn.succ)
  | .mutableVar index =>
    .mutableVar (if index < deBruijn then index else index - 1)
  | .predefException name => .predefException name
  | .primitive p => .primitive p
  | .scalarOperation (.cast source destination arg) =>
    .scalarOperation
      (.cast source destination (arg.substitute replacement deBruijn))
  | .scalarOperation (.unary width operation arg) =>
    .scalarOperation
      (.unary width operation (arg.substitute replacement deBruijn))
  | .scalarOperation (.binary width operation lhs rhs) =>
    .scalarOperation
      (.binary width operation
        (lhs.substitute replacement deBruijn)
        (rhs.substitute replacement deBruijn))
  | .staticCatch body nParams handler =>
    .staticCatch
      (body.substitute replacement deBruijn)
      nParams
      (handler.substitute replacement (deBruijn + nParams))
  | .staticRaise label args =>
    .staticRaise label (args.map (·.substitute replacement deBruijn))
  | .stringSwitch scrutinee cases default =>
    .stringSwitch
      (scrutinee.substitute replacement deBruijn)
      (cases.attach.map fun ⟨{ bytes, body }, _⟩ =>
        { bytes, body := body.substitute replacement deBruijn })
      (default.attach.map fun ⟨default, _⟩ =>
        default.substitute replacement deBruijn)
  | .switch scrutinee nImmediates nBlocks immediates blocks failAction =>
    .switch
      (scrutinee.substitute replacement deBruijn)
      nImmediates
      nBlocks
      (immediates.attach.map fun ⟨{ immediate, body }, _⟩ =>
        { immediate, body := body.substitute replacement deBruijn })
      (blocks.attach.map fun ⟨{ tag, body }, _⟩ =>
        { tag, body := body.substitute replacement deBruijn })
      (failAction.attach.map fun ⟨failAction, _⟩ =>
        failAction.substitute replacement deBruijn)
  | .tryWith body handler =>
    .tryWith
      (body.substitute replacement deBruijn)
      (handler.substitute replacement deBruijn.succ)
  | .val value => .val value
  | .var index =>
    if index < deBruijn then .var index else
    if index = deBruijn then .val replacement else
    .var (index - 1)
  | .whileLoop condition body =>
    .whileLoop
      (condition.substitute replacement deBruijn)
      (body.substitute replacement deBruijn)
termination_by expr => expr
decreasing_by
  all_goals first
    | decreasing_tactic
    | (rename_i member
       have := List.sizeOf_lt_of_mem member
       simp_all
       omega)

@[simp]
def Expr.substituteAll (replacements : List Value) : Expr → Expr :=
  replacements.foldr Expr.substitute

@[simp]
def Expr.substituteCompilationUnits!
    (dependencies : List (String × Value))
    : Expr → Expr
  | .apply func arg =>
    .apply
      (func.substituteCompilationUnits! dependencies)
      (arg.substituteCompilationUnits! dependencies)
  | .assign index value =>
    .assign index (value.substituteCompilationUnits! dependencies)
  | .compilationUnit fullyQualifiedName =>
    match List.lookup fullyQualifiedName dependencies with
    | .some dependency => .val dependency
    | .none =>
      panic! s!"no dependency compilation unit named \"{fullyQualifiedName}\""
  | .field indexInto index =>
    .field (indexInto.substituteCompilationUnits! dependencies) index
  | .forLoop start stop direction body =>
    .forLoop
      (start.substituteCompilationUnits! dependencies)
      (stop.substituteCompilationUnits! dependencies)
      direction
      (body.substituteCompilationUnits! dependencies)
  | .function body =>
    .function (body.substituteCompilationUnits! dependencies)
  | .letBinding bound body =>
    .letBinding
      (bound.substituteCompilationUnits! dependencies)
      (body.substituteCompilationUnits! dependencies)
  | .letRec bindings body =>
    .letRec
      (bindings.map (Expr.substituteCompilationUnits! dependencies))
      (body.substituteCompilationUnits! dependencies)
  | .mutableLet bound body =>
    .mutableLet
      (bound.substituteCompilationUnits! dependencies)
      (body.substituteCompilationUnits! dependencies)
  | .mutableVar index => .mutableVar index
  | .predefException name => .predefException name
  | .primitive p => .primitive p
  | .scalarOperation (.cast source destination arg) =>
    .scalarOperation
      (.cast source destination (arg.substituteCompilationUnits! dependencies))
  | .scalarOperation (.unary width operation arg) =>
    .scalarOperation
      (.unary width operation (arg.substituteCompilationUnits! dependencies))
  | .scalarOperation (.binary width operation lhs rhs) =>
    .scalarOperation
      (.binary width operation
        (lhs.substituteCompilationUnits! dependencies)
        (rhs.substituteCompilationUnits! dependencies))
  | .staticCatch body nParams handler =>
    .staticCatch
      (body.substituteCompilationUnits! dependencies)
      nParams
      (handler.substituteCompilationUnits! dependencies)
  | .staticRaise label args =>
    .staticRaise label
      (args.map (Expr.substituteCompilationUnits! dependencies))
  | .stringSwitch scrutinee cases default =>
    .stringSwitch
      (scrutinee.substituteCompilationUnits! dependencies)
      (cases.attach.map fun ⟨{ bytes, body }, _⟩ =>
        { bytes, body := body.substituteCompilationUnits! dependencies })
      (default.attach.map fun ⟨default, _⟩ =>
        default.substituteCompilationUnits! dependencies)
  | .switch scrutinee nImmediates nBlocks immediates blocks failAction =>
    .switch
      (scrutinee.substituteCompilationUnits! dependencies)
      nImmediates
      nBlocks
      (immediates.attach.map fun ⟨{ immediate, body }, _⟩ =>
        { immediate, body := body.substituteCompilationUnits! dependencies })
      (blocks.attach.map fun ⟨{ tag, body }, _⟩ =>
        { tag, body := body.substituteCompilationUnits! dependencies })
      (failAction.attach.map fun ⟨failAction, _⟩ =>
        failAction.substituteCompilationUnits! dependencies)
  | .tryWith body handler =>
    .tryWith
      (body.substituteCompilationUnits! dependencies)
      (handler.substituteCompilationUnits! dependencies)
  | .val value => .val value
  | .var index => .var index
  | .whileLoop condition body =>
    .whileLoop
      (condition.substituteCompilationUnits! dependencies)
      (body.substituteCompilationUnits! dependencies)
termination_by expr => expr
decreasing_by
  all_goals first
    | decreasing_tactic
    | (rename_i member
       have := List.sizeOf_lt_of_mem member
       simp_all
       omega)

attribute [pp_nodot]
  -- ValType
  ValType.arrow ValType.constr ValType.firstClassModule ValType.poly
  ValType.product ValType.var
  -- Expr
  Expr.apply Expr.assign Expr.compilationUnit Expr.field Expr.forLoop
  Expr.function Expr.letBinding Expr.letRec Expr.mutableLet Expr.mutableVar
  Expr.predefException Expr.primitive Expr.scalarOperation Expr.staticCatch
  Expr.staticRaise Expr.stringSwitch Expr.switch Expr.tryWith Expr.val Expr.var
  Expr.whileLoop
  -- Please keep this up to date when adding new constructors!

open Lean Meta PrettyPrinter Delaborator SubExpr

/-- Instead of printing `Oxbow.Model.A.B.C...Z.foo`, print `.foo`. -/
@[delab app]
def delabCtor : Delab := do
  let expr ← getExpr
  let .const name _ := expr.getAppFn | failure
  unless (`Oxbow.Model).isPrefixOf name do failure
  let env ← getEnv
  let .some (.ctorInfo _) := env.find? name | failure
  let dotted ← `(.$(mkIdent (Name.mkSimple name.getString!)))
  match ← delabApp with
  | `($_:ident) => pure dotted
  | `($_:ident $args*) => `($dotted $args*)
  | other => pure other

end Oxbow.Model
