import Lean
namespace Oxbow.Model

inductive PredefinedType : Type where
  | addr
  | addrImm
  | array
  | atomicLoc
  | bool
  | box
  | bytes
  | char
  | continuation
  | eff
  | eval
  | exn
  | expr
  | extensionConstructor
  | float
  | float16x16
  | float16x32
  | float16x8
  | float32
  | float32U
  | float32x16
  | float32x4
  | float32x8
  | float64x2
  | float64x4
  | float64x8
  | floatarray
  | iarray
  | idxAtomic
  | idxImm
  | idxMut
  | int
  | int16
  | int16x16
  | int16x32
  | int16x8
  | int32
  | int32U
  | int32x16
  | int32x4
  | int32x8
  | int64
  | int64U
  | int64x2
  | int64x4
  | int64x8
  | int8
  | int8x16
  | int8x32
  | int8x64
  | lazyT
  | lexingPosition
  | list
  | mask
  | nativeint
  | nativeintU
  | option
  | orNull
  | string
  | uint16U
  | uint32U
  | uint64U
  | uint8U
  | unativeintU
  | unit
deriving Repr

inductive ModulePath : Type where
  | apply (functor : ModulePath) (argument : ModulePath)
  /--
  An imported dependency.
  Note that only its signature is accessible;
  its implementation is invisible for modularity.
  -/
  | compilationUnit (fullyQualifiedName : String)
  | inContext (deBruijn : Nat)
  | submodule (within : ModulePath) (index : Nat)
deriving Repr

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
deriving Repr

inductive UnaryScalarOperation : Type where
  | byteSwap
  | negate
  | bitwiseNot
  | predecessor
  | successor
deriving Repr

inductive Signedness : Type where
  | signed
  | unsigned
deriving Repr

inductive IntegralBinaryScalarOperation : Type where
  | add
  | bitwiseAnd
  | divide (isSafe : Bool) (signedness : Signedness)
  | modulo (isSafe : Bool) (signedness : Signedness)
  | multiply
  | bitwiseOr
  | subtract
  | bitwiseXor
deriving Repr

inductive ShiftOperation : Type where
  | arithmeticShiftRight
  | logicalShiftLeft
  | logicalShiftRight
deriving Repr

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
deriving Repr

inductive BinaryScalarOperation : Type where
  | integral (integral : IntegralBinaryScalarOperation)
  | shift (shift : ShiftOperation)
  | integerComparison (integerComparison : IntegerComparison)
  | threeWayCompare (signedness : Signedness)
deriving Repr

inductive FloatWidth : Type where
  | float32
  | float64
  | unboxedFloat32
  | unboxedFloat64
deriving Repr

inductive ScalarWidth : Type where
  | integral (width : IntegralWidth)
  | floating (width : FloatWidth)
deriving Repr

inductive FloatUnaryOperation : Type where
  | absolute
  | negate
deriving Repr

inductive FloatArithmetic : Type where
  | add
  | divide
  | multiply
  | subtract
deriving Repr

inductive FloatComparison : Type where
  | equal
  | notEqual
  | lessThan
  | notLessThan
  | greaterThan
  | notGreaterThan
  | lessEqual
  | notLessEqual
  | greaterEqual
  | notGreaterEqual
deriving Repr

inductive FloatBinaryScalarOperation : Type where
  | arithmetic (arithmetic : FloatArithmetic)
  | comparison (comparison : FloatComparison)
  | threeWayCompare
deriving Repr

structure Immediate : Type where
  bitsAboveLsb : BitVec 63
deriving Repr

inductive BlockKind : Type where
  | values
  | bytes
  | closure
  | custom
  | notYetSupported
deriving Repr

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
deriving Repr

inductive LazyBlockTag : Type where
  | lazy
  | forward
deriving Repr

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
deriving Repr

inductive LoadStoreContainer : Type where
  | string
  | bytes
deriving Repr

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
  | bigarrayDim (dimension : Nat)
  | bigarrayGet (boundsChecked : Bool) (dimensions : Nat)
  | bigarraySet (boundsChecked : Bool) (dimensions : Nat)
  | bytesGet (boundsChecked : Bool)
  | bytesLength
  | bytesSet (boundsChecked : Bool)
  | cCall (name : String)
  | compileTimeConstant (constant : CompileTimeConstant)
  | «continue»
  | cpuRelax
  | discontinue
  | discontinueWithBacktrace
  | dlsGet
  | domainIndex
  | duplicateArray (mutability : Mutability)
  | floatField (index : Nat)
  | getIdx
  | ignore
  | isInt
  | isNull
  | isOut
  | load
      (container : LoadStoreContainer)
      (bits : Nat)
      (signed : Bool)
      (result : IntegralWidth)
      (boundsChecked : Bool)
  | makeArray (mutability : Mutability)
  | makeBlock (mutability : Mutability) (nFields : Nat) (tag : UInt8)
  | makeFloatBlock (mutability : Mutability)
  | makeLazyBlock (tag : LazyBlockTag)
  | mutableField (index : Nat)
  | not
  | objDup
  | offsetRef (delta : Int)
  | perform
  | physicalEquality
  | poll
  | raise
  | reperform
  | setField (index : Nat)
  | setFieldComputed
  | setFloatField (index : Nat)
  | setIdx
  | store
      (container : LoadStoreContainer)
      (bits : Nat)
      (argument : IntegralWidth)
      (boundsChecked : Bool)
  | stringGet (boundsChecked : Bool)
  | stringLength
  | threadSelfId
  | tlsGet
  | unboxUnit
  | withStack
  | withStackPreemptible
deriving Repr

inductive MethodKind : Type where
  | self
  | «public»
  | cached
deriving Repr

inductive CustomOperations : Type where
  | boxedInt32
  | boxedInt64
  | boxedNativeint
deriving Repr

inductive Direction : Type where
  | upto
  | downto
deriving Repr

mutual
  inductive Expr : Type where
    | apply (func : Expr) (arg : Expr)
    | assign (deBruijn : Nat) (value : Expr)
    | compilationUnit (fullyQualifiedName : String)
    | field (indexInto : Expr) (index : Nat)
    | forLoop (start : Expr) (stop : Expr) (direction : Direction) (body : Expr)
    | function (body : Expr)
    /- CR-soon wsturgeon: maybe translate to `(fun -> body) bound`? -/
    | letBinding (bound : Expr) (body : Expr)
    | letRec (bindings : List Expr) (body : Expr)
    | mutableLet (bound : Expr) (body : Expr)
    | mutableVar (deBruijn : Nat)
    | predefException (name : String)
    | primitive (primitive : Primitive)
    /- CR-soon wsturgeon: maybe applied without its arguments? -/
    | scalarOperation (operation : ScalarOperation)
    | send
        (kind : MethodKind)
        (method : Expr)
        (object : Expr)
        (args : List Expr)
    | staticCatch (body : Expr) (nParams : Nat) (handler : Expr)
    | staticRaise (label : Nat) (args : List Expr)
    | stringSwitch
        (scrutinee : Expr)
        (cases : List StringSwitchCase)
        (default : Option Expr)
    /- CR-soon wsturgeon: maybe applied without its scrutinee? -/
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
  deriving Repr

  inductive Value : Type where
    | immediate (imm : Immediate)
    | indirection (ptr : Indirection)
    | null
  deriving Repr

  inductive Indirection : Type where
    | noMutableFields (block : Block)
  deriving Repr

  structure Block : Type where
    tag : UInt8
    contents : BlockContents (BlockKind.ofTag tag)
  deriving Repr

  inductive BlockContents : BlockKind → Type where
    | values (fields : List Value) : BlockContents .values
    | bytes (data : List UInt8) : BlockContents .bytes
    | closure (body : Expr) : BlockContents .closure
    | custom (operations : CustomOperations) (payload : BitVec 64)
        : BlockContents .custom
  deriving Repr

  inductive ScalarOperation : Type where
    | cast (source : ScalarWidth) (destination : ScalarWidth) (arg : Expr)
    | unary
        (width : IntegralWidth)
        (operation : UnaryScalarOperation)
        (arg : Expr)
    | binary
        (width : IntegralWidth)
        (operation : BinaryScalarOperation)
        (lhs : Expr)
        (rhs : Expr)
    | floatUnary
        (width : FloatWidth)
        (operation : FloatUnaryOperation)
        (arg : Expr)
    | floatBinary
        (width : FloatWidth)
        (operation : FloatBinaryScalarOperation)
        (lhs : Expr)
        (rhs : Expr)
  deriving Repr

  structure ImmediateSwitchCase : Type where
    immediate : Immediate
    body : Expr
  deriving Repr

  structure BlockSwitchCase : Type where
    tag : UInt8
    body : Expr
  deriving Repr

  structure StringSwitchCase : Type where
    bytes : List UInt8
    body : Expr
  deriving Repr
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
    | object
        (methodNames : List String)
        (methodTypes : List ValType)
        (rest : Option ValType)
    | poly (body : ValType)
    | product (components : List ValType)
    | quote (body : ValType)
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
    | .object methodNames methodTypes rest =>
      .object methodNames
        (methodTypes.map (·.parameterize))
        (match rest with
          | .none => .none
          | .some rest => .some rest.parameterize)
    | .poly body => .poly body.parameterize
    | .product components => .product (components.map (·.parameterize))
    | .quote body => .quote body.parameterize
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
def Expr.substituteExpr
    (container : Expr)
    (replacement : Expr)
    (deBruijn : Nat := 0)
    : Expr :=
  match container with
  | .apply func arg =>
    .apply
      (func.substituteExpr replacement deBruijn)
      (arg.substituteExpr replacement deBruijn)
  | .assign index value =>
    .assign
      (if index < deBruijn then index else index - 1)
      (value.substituteExpr replacement deBruijn)
  | .compilationUnit fullyQualifiedName => .compilationUnit fullyQualifiedName
  | .field indexInto index =>
    .field (indexInto.substituteExpr replacement deBruijn) index
  | .forLoop start stop direction body =>
    .forLoop
      (start.substituteExpr replacement deBruijn)
      (stop.substituteExpr replacement deBruijn)
      direction
      (body.substituteExpr replacement deBruijn.succ)
  | .function body => .function (body.substituteExpr replacement deBruijn.succ)
  | .letBinding bound body =>
    .letBinding
      (bound.substituteExpr replacement deBruijn)
      (body.substituteExpr replacement deBruijn.succ)
  | .letRec bindings body =>
    .letRec
      (bindings.map (·.substituteExpr replacement (deBruijn + bindings.length)))
      (body.substituteExpr replacement (deBruijn + bindings.length))
  | .mutableLet bound body =>
    .mutableLet
      (bound.substituteExpr replacement deBruijn)
      (body.substituteExpr replacement deBruijn.succ)
  | .mutableVar index =>
    .mutableVar (if index < deBruijn then index else index - 1)
  | .predefException name => .predefException name
  | .primitive p => .primitive p
  | .scalarOperation (.cast source destination arg) =>
    .scalarOperation
      (.cast source destination (arg.substituteExpr replacement deBruijn))
  | .scalarOperation (.unary width operation arg) =>
    .scalarOperation
      (.unary width operation (arg.substituteExpr replacement deBruijn))
  | .scalarOperation (.binary width operation lhs rhs) =>
    .scalarOperation
      (.binary width operation
        (lhs.substituteExpr replacement deBruijn)
        (rhs.substituteExpr replacement deBruijn))
  | .scalarOperation (.floatUnary width operation arg) =>
    .scalarOperation
      (.floatUnary width operation (arg.substituteExpr replacement deBruijn))
  | .scalarOperation (.floatBinary width operation lhs rhs) =>
    .scalarOperation
      (.floatBinary width operation
        (lhs.substituteExpr replacement deBruijn)
        (rhs.substituteExpr replacement deBruijn))
  | .send kind method object args =>
    .send kind
      (method.substituteExpr replacement deBruijn)
      (object.substituteExpr replacement deBruijn)
      (args.map (·.substituteExpr replacement deBruijn))
  | .staticCatch body nParams handler =>
    .staticCatch
      (body.substituteExpr replacement deBruijn)
      nParams
      (handler.substituteExpr replacement (deBruijn + nParams))
  | .staticRaise label args =>
    .staticRaise label (args.map (·.substituteExpr replacement deBruijn))
  | .stringSwitch scrutinee cases default =>
    .stringSwitch
      (scrutinee.substituteExpr replacement deBruijn)
      (cases.attach.map fun ⟨{ bytes, body }, _⟩ =>
        { bytes, body := body.substituteExpr replacement deBruijn })
      (default.attach.map fun ⟨default, _⟩ =>
        default.substituteExpr replacement deBruijn)
  | .switch scrutinee nImmediates nBlocks immediates blocks failAction =>
    .switch
      (scrutinee.substituteExpr replacement deBruijn)
      nImmediates
      nBlocks
      (immediates.attach.map fun ⟨{ immediate, body }, _⟩ =>
        { immediate, body := body.substituteExpr replacement deBruijn })
      (blocks.attach.map fun ⟨{ tag, body }, _⟩ =>
        { tag, body := body.substituteExpr replacement deBruijn })
      (failAction.attach.map fun ⟨failAction, _⟩ =>
        failAction.substituteExpr replacement deBruijn)
  | .tryWith body handler =>
    .tryWith
      (body.substituteExpr replacement deBruijn)
      (handler.substituteExpr replacement deBruijn.succ)
  | .val value => .val value
  | .var index =>
    if index < deBruijn then .var index else
    if index = deBruijn then replacement else
    .var (index - 1)
  | .whileLoop condition body =>
    .whileLoop
      (condition.substituteExpr replacement deBruijn)
      (body.substituteExpr replacement deBruijn)
termination_by container
decreasing_by
  all_goals first
    | decreasing_tactic
    | (rename_i member
       have := List.sizeOf_lt_of_mem member
       simp_all
       omega)

@[simp]
def Expr.substitute
    (replacement : Value)
    (deBruijn : Nat := 0)
    : Expr → Expr :=
  (·.substituteExpr (deBruijn := deBruijn) (.val replacement))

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
  | .scalarOperation (.floatUnary width operation arg) =>
    .scalarOperation
      (.floatUnary width operation (arg.substituteCompilationUnits! dependencies))
  | .scalarOperation (.floatBinary width operation lhs rhs) =>
    .scalarOperation
      (.floatBinary width operation
        (lhs.substituteCompilationUnits! dependencies)
        (rhs.substituteCompilationUnits! dependencies))
  | .send kind method object args =>
    .send kind
      (method.substituteCompilationUnits! dependencies)
      (object.substituteCompilationUnits! dependencies)
      (args.map (·.substituteCompilationUnits! dependencies))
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

@[simp]
def Expr.unrollRecursiveBindings (bindings : List Expr) (body : Expr) : Expr :=
  bindings.foldr
    (fun binding body => body.substituteExpr (.letRec bindings binding))
    body

attribute [pp_nodot]
  -- ValType
  ValType.arrow ValType.constr ValType.firstClassModule ValType.object
  ValType.poly ValType.product ValType.quote ValType.var
  -- Expr
  Expr.apply Expr.assign Expr.compilationUnit Expr.field Expr.forLoop
  Expr.function Expr.letBinding Expr.letRec Expr.mutableLet Expr.mutableVar
  Expr.predefException Expr.primitive Expr.scalarOperation Expr.staticCatch
  Expr.send Expr.staticRaise Expr.stringSwitch Expr.switch Expr.tryWith Expr.val
  Expr.var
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
