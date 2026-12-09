import Lean

universe u a b c l r

inductive _root_.List.ForAll {α : Type u} (condition : α → Prop)
    : List α → Prop where
  | nil : [].ForAll condition
  | cons {head : α}
      (headHolds : condition head) {tail : List α}
      (tailHolds : tail.ForAll condition)
      : (head :: tail).ForAll condition

inductive _root_.List.ForAllPairs {L : Type l} {R : Type r}
    (condition : L → R → Prop)
    : List L → List R → Prop where
  | nil : [].ForAllPairs condition []
  | cons {lhsHead rhsHead}
      (headsHold : condition lhsHead rhsHead) {lhsTail : List L} {rhsTail}
      (tailsHold : lhsTail.ForAllPairs condition rhsTail)
      : (lhsHead :: lhsTail).ForAllPairs condition (rhsHead :: rhsTail)

inductive _root_.List.ForAllTriples {A : Type a} {B : Type b} {C : Type c}
    (condition : A → B → C → Prop)
    : List A → List B → List C → Prop where
  | nil : [].ForAllTriples condition [] []
  | cons {aHead bHead cHead}
      (headsHold : condition aHead bHead cHead) {aTail : List A} {bTail} {cTail}
      (tailsHold : aTail.ForAllTriples condition bTail cTail)
      : (aHead :: aTail).ForAllTriples
          condition
          (bHead :: bTail)
          (cHead :: cTail)

def _root_.List.decideForAllPairsCons {L : Type l} {R : Type r}
    {condition : L → R → Prop} {lhsHead : L} {rhsHead : R}
    {lhsTail : List L} {rhsTail : List R}
    (decideHeads : Decidable (condition lhsHead rhsHead))
    (decideTails : Decidable (lhsTail.ForAllPairs condition rhsTail))
    : Decidable ((lhsHead :: lhsTail).ForAllPairs condition (rhsHead :: rhsTail)) :=
  match decideHeads, decideTails with
  | .isTrue headsHold, .isTrue tailsHold => .isTrue (.cons headsHold tailsHold)
  | .isFalse headsDon'tHold, _ =>
    .isFalse fun | .cons headsHold _ => headsDon'tHold headsHold
  | _, .isFalse tailsDon'tHold =>
    .isFalse fun | .cons _ tailsHold => tailsDon'tHold tailsHold

instance _root_.List.decideForAllPairs {L : Type l} {R : Type r}
    {condition : L → R → Prop}
    [decideCondition : ∀ lhs rhs, Decidable (condition lhs rhs)]
    : (lhs : List L) → (rhs : List R) → Decidable (lhs.ForAllPairs condition rhs)
  | [], [] => .isTrue .nil
  | lhsHead :: lhsTail, rhsHead :: rhsTail =>
    List.decideForAllPairsCons
      (decideCondition lhsHead rhsHead)
      (List.decideForAllPairs lhsTail rhsTail)
  | [], _ :: _ | _ :: _, [] => .isFalse nofun

theorem _root_.List.ForAllTriples.ForAllPairs
    {A : Type a} {B : Type b} {C : Type c}
    {condition : A → B → C → Prop} {condition' : A → B → Prop}
    (project : ∀ {a b c}, condition a b c → condition' a b)
    {as : List A} {bs : List B} {cs : List C}
    (triples : as.ForAllTriples condition bs cs)
    : as.ForAllPairs condition' bs := by
  induction triples with
  | nil => exact .nil
  | cons headsHold _ tailsHold => exact .cons (project headsHold) tailsHold

theorem _root_.List.ForAllTriples.flip
    {A : Type a} {B : Type b} {C : Type c}
    {condition : A → B → C → Prop}
    {as : List A} {bs : List B} {cs : List C}
    (triples : as.ForAllTriples condition bs cs)
    : as.ForAllTriples (fun a c b => condition a b c) cs bs := by
  induction triples with
  | nil => exact .nil
  | cons headsHold _ tailsHold =>
    exact .cons (condition := fun a c b => condition a b c) headsHold tailsHold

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
deriving DecidableEq, Repr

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

inductive Nullability : Type where
  | nonNull
  | nullable
deriving Repr

inductive ArrayKind : Type where
  | floats
  | generalValues
  | immediates
  | nonFloats
deriving Repr

inductive BitWidth32Or64 : Type where
  | bitWidth32
  | bitWidth64
deriving Repr

inductive BitWidth32Or64OrNative : Type where
  | nativeBitWidth
  | platformIndependent (bitWidth : BitWidth32Or64)
deriving Repr

mutual
  structure ValueKind : Type where
    nonNull : NonNullValueKind
    nullability : Nullability
  deriving Repr

  inductive NonNullValueKind : Type where
    | array (kind : ArrayKind)
    | boxedFloat (bitWidth : BitWidth32Or64)
    | boxedInt (bitWidth : BitWidth32Or64OrNative)
    | generalValue
    | immediate
    | variant
        (blockCtorKinds : List BlockConstructorKind)
        (immediates : List Immediate)
  deriving Repr

  structure BlockConstructorKind : Type where
    tag : UInt8
    shape : BlockConstructorShape
  deriving Repr

  inductive BlockConstructorShape : Type where
    | undetermined
    | uniform (valueKinds : List ValueKind)
  deriving Repr
end

@[simp]
def ValueKind.genVal : ValueKind :=
  { nonNull := .generalValue, nullability := .nonNull }

inductive Layout : Type where
  | top
  | value (valueKind : ValueKind)
  | void
deriving Repr

@[simp]
def Layout.genVal : Layout := .value .genVal

inductive TypeParameterLayout : Type where
  | fixedLayout (layout : Layout)
  | layoutPolymorphic
deriving Repr

@[simp]
def TypeParameterLayout.genVal : TypeParameterLayout := .fixedLayout .genVal

inductive LawFlag : Type where
  | testable
  | provable
deriving Repr

mutual
  inductive Expr : Type where
    | apply (func : Expr) (arg : Expr)
    | assign (deBruijn : Nat) (value : Expr)
    | compilationUnit (fullyQualifiedName : String)
    | field (indexInto : Expr) (index : Nat)
    | forLoop (start : Expr) (stop : Expr) (direction : Direction) (body : Expr)
    | function (layout : Layout) (body : Expr)
    /- CR-soon wsturgeon: maybe translate to `(fun -> body) bound`? -/
    | letBinding (layout : Layout) (bound : Expr) (body : Expr)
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
    | block (indirection : Indirection)
    | immediate (imm : Immediate)
    | null
    | unboxed (bitWidth : Nat) (bits : BitVec bitWidth)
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
    | closure (layout : Layout) (body : Expr) : BlockContents .closure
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
  | .block (.noMutableFields { tag, contents }) =>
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
  .block (.noMutableFields { tag := 252, contents := .bytes bytes })

instance : Inhabited Value where
  default :=
    "This is the default `Value` from its `Inhabited Value` instance."
    |>.toUTF8
    |>.toList
    |> Value.string

mutual
  inductive ValueKind.CanRepresent : ValueKind → Value → Prop where
    | null {nonNull}
        : ValueKind.CanRepresent { nonNull, nullability := .nullable } .null
    | nonNull {nonNull : NonNullValueKind} {value}
        (nonNullCanRepresentValue : nonNull.CanRepresent value) {nullability}
        : ValueKind.CanRepresent { nonNull, nullability } value

  inductive NonNullValueKind.CanRepresent
      : NonNullValueKind → Value → Prop where
    | generalValueBlock {block}
        : NonNullValueKind.generalValue
          |>.CanRepresent (.block (.noMutableFields block))
    | generalValueImmediate {imm}
        : NonNullValueKind.generalValue |>.CanRepresent (.immediate imm)
    | immediate {imm}
        : NonNullValueKind.immediate |>.CanRepresent (.immediate imm)
    | variantBlock {blockCtorKinds : List BlockConstructorKind}
        {blockCtorKind : BlockConstructorKind}
        (blockCtorKindInBlockCtorKinds : blockCtorKind ∈ blockCtorKinds) {block}
        (blockCtorKindCanRepresentBlock : blockCtorKind.CanRepresent block)
        {immediates}
        : NonNullValueKind.variant blockCtorKinds immediates
          |>.CanRepresent (.block (.noMutableFields block))
    | variantImmediate {immediates : List Immediate} {imm}
        (immInImmediates : imm ∈ immediates) {blocks}
        : NonNullValueKind.variant blocks immediates
          |>.CanRepresent (.immediate imm)

  inductive BlockConstructorKind.CanRepresent
      : BlockConstructorKind → Block → Prop where
    | representableTagAndShape {shape : BlockConstructorShape} {values}
        (shapeCanRepresentValues : shape.CanRepresent values) {tag}
        (tagDenotesABlockOfValues : BlockKind.ofTag tag = .values)
        : BlockConstructorKind.CanRepresent
            { tag, shape }
            { tag, contents := tagDenotesABlockOfValues ▸ .values values }

  inductive BlockConstructorShape.CanRepresent
      : BlockConstructorShape → List Value → Prop where
    | undetermined {values}
        : BlockConstructorShape.undetermined.CanRepresent values
    | uniform {valueKinds values}
        (valueKindsCanRepresentValues
          : valueKinds.ForAllPairs ValueKind.CanRepresent values)
        : BlockConstructorShape.uniform valueKinds |>.CanRepresent values
end

inductive Layout.CanRepresent : Layout → Value → Prop where
  | top {value} : Layout.top |>.CanRepresent value
  | value {valueKind : ValueKind} {value}
      (valueKindCanRepresentValue : valueKind.CanRepresent value)
      : Layout.value valueKind |>.CanRepresent value
  | void {nil : BitVec 0} : Layout.void |>.CanRepresent (.unboxed 0 nil)

theorem NonNullValueKind.can'tRepresentNull (valueKind : NonNullValueKind)
    : ¬ valueKind.CanRepresent .null := by
  intro impossible
  cases impossible with

theorem BlockConstructorKind.CanRepresent.tagsAgree
    {blockCtorKind : BlockConstructorKind} {block : Block}
    (canRepresent : blockCtorKind.CanRepresent block)
    : blockCtorKind.tag = block.tag := by
  cases canRepresent
  rfl

theorem BlockConstructorKind.CanRepresent.tagDenotesABlockOfValues
    {blockCtorKind : BlockConstructorKind} {block : Block}
    (canRepresent : blockCtorKind.CanRepresent block)
    : BlockKind.ofTag block.tag = .values := by
  cases canRepresent
  assumption

theorem BlockConstructorKind.CanRepresent.shapeCanRepresentValues
    {shape : BlockConstructorShape} {tag : UInt8}
    {tagDenotesABlockOfValues : BlockKind.ofTag tag = .values}
    {values : List Value}
    (canRepresent :
      BlockConstructorKind.CanRepresent
        { tag, shape }
        { tag, contents := tagDenotesABlockOfValues ▸ .values values })
    : shape.CanRepresent values := by
  generalize blockEq :
      ({ tag, contents := tagDenotesABlockOfValues ▸ .values values } : Block) =
        block at canRepresent
  cases canRepresent with
  | representableTagAndShape shapeCanRepresentValues =>
    obtain ⟨-, contentsEq⟩ := Block.mk.inj blockEq
    have valuesEq : BlockContents.values values = .values _ :=
      eq_of_heq ((eqRec_heq _ _).symm.trans (contentsEq.trans (eqRec_heq _ _)))
    cases valuesEq
    exact shapeCanRepresentValues

def BlockConstructorKind.decideCanRepresentContents
    {shape : BlockConstructorShape}
    (decideShape : (values : List Value) → Decidable (shape.CanRepresent values))
    (tag : UInt8)
    {kind : BlockKind}
    (tagDenotesKind : BlockKind.ofTag tag = kind)
    (contents : BlockContents kind)
    : Decidable
        (BlockConstructorKind.CanRepresent
          { tag, shape }
          { tag, contents := tagDenotesKind ▸ contents }) :=
  match kind, tagDenotesKind, contents with
  | .values, tagDenotesKind, .values values =>
    match decideShape values with
    | .isTrue shapeCanRepresentValues =>
      .isTrue (.representableTagAndShape shapeCanRepresentValues tagDenotesKind)
    | .isFalse shapeCan'tRepresentValues =>
      .isFalse fun canRepresent =>
        shapeCan'tRepresentValues
          (canRepresent.shapeCanRepresentValues
            (tagDenotesABlockOfValues := tagDenotesKind))
  | .bytes, tagDenotesKind, .bytes _
  | .closure, tagDenotesKind, .closure _ _
  | .custom, tagDenotesKind, .custom _ _ =>
    .isFalse fun canRepresent =>
      nomatch canRepresent.tagDenotesABlockOfValues.symm.trans tagDenotesKind

mutual
  def ValueKind.decideCanRepresent (valueKind : ValueKind) (value : Value)
      : Decidable (valueKind.CanRepresent value) :=
    let { nonNull, nullability } := valueKind
    match v : value with
    | .null =>
      match nullability with
      | .nullable => .isTrue .null
      | .nonNull => .isFalse nofun
    | .block _ | .immediate _ | .unboxed _ _ =>
      v ▸
      match nonNull.decideCanRepresent value with
      | .isTrue nonNullCanRepresentValue =>
        .isTrue (.nonNull nonNullCanRepresentValue)
      | .isFalse nonNullCan'tRepresentValue =>
        .isFalse fun impossible => by
          cases impossible with
          | null => simp at v
          | nonNull nonNullCanRepresentValue =>
            exact nonNullCan'tRepresentValue nonNullCanRepresentValue

  def NonNullValueKind.decideCanRepresent
      (valueKind : NonNullValueKind)
      (value : Value)
      : Decidable (valueKind.CanRepresent value) :=
    match valueKind, value with
    | .generalValue, .block (.noMutableFields _) => .isTrue .generalValueBlock
    | .generalValue, .immediate _ => .isTrue .generalValueImmediate
    | .immediate, .immediate _ => .isTrue .immediate
    | .variant blockCtorKinds _, .block (.noMutableFields block) =>
      match BlockConstructorKind.decideAnyCanRepresent blockCtorKinds block with
      | .isTrue someBlockCtorKindCanRepresentBlock =>
        .isTrue (by
          obtain ⟨_, blockCtorKindInBlockCtorKinds, blockCtorKindCanRepresentBlock⟩ :=
            someBlockCtorKindCanRepresentBlock
          exact .variantBlock blockCtorKindInBlockCtorKinds blockCtorKindCanRepresentBlock)
      | .isFalse noBlockCtorKindCanRepresentBlock =>
        .isFalse fun
          | .variantBlock blockCtorKindInBlockCtorKinds blockCtorKindCanRepresentBlock =>
            noBlockCtorKindCanRepresentBlock
              ⟨_, blockCtorKindInBlockCtorKinds, blockCtorKindCanRepresentBlock⟩
    | .variant _ immediates, .immediate imm =>
      if immInImmediates : imm ∈ immediates then
        .isTrue (.variantImmediate immInImmediates)
      else
        .isFalse fun
          | .variantImmediate immInImmediates' => immInImmediates immInImmediates'
    | _, .null | _, .unboxed _ _
    | .immediate, .block _
    | .array _, _ | .boxedFloat _, _ | .boxedInt _, _ => .isFalse nofun

  def BlockConstructorKind.decideAnyCanRepresent
      (blockCtorKinds : List BlockConstructorKind)
      (block : Block)
      : Decidable (∃ blockCtorKind ∈ blockCtorKinds, blockCtorKind.CanRepresent block) :=
    match blockCtorKinds with
    | [] => .isFalse nofun
    | blockCtorKind :: blockCtorKinds =>
      match blockCtorKind.decideCanRepresent block with
      | .isTrue blockCtorKindCanRepresentBlock =>
        .isTrue ⟨blockCtorKind, List.mem_cons_self, blockCtorKindCanRepresentBlock⟩
      | .isFalse blockCtorKindCan'tRepresentBlock =>
        match BlockConstructorKind.decideAnyCanRepresent blockCtorKinds block with
        | .isTrue someBlockCtorKindCanRepresentBlock =>
          .isTrue (by
            obtain ⟨other, otherInBlockCtorKinds, otherCanRepresentBlock⟩ :=
              someBlockCtorKindCanRepresentBlock
            exact ⟨other, List.mem_cons_of_mem _ otherInBlockCtorKinds, otherCanRepresentBlock⟩)
        | .isFalse noBlockCtorKindCanRepresentBlock =>
          .isFalse fun ⟨other, otherInBlockCtorKinds, otherCanRepresentBlock⟩ => by
            cases otherInBlockCtorKinds with
            | head => exact blockCtorKindCan'tRepresentBlock otherCanRepresentBlock
            | tail _ otherInBlockCtorKinds =>
              exact noBlockCtorKindCanRepresentBlock
                ⟨other, otherInBlockCtorKinds, otherCanRepresentBlock⟩

  def BlockConstructorKind.decideCanRepresent
      (blockCtorKind : BlockConstructorKind)
      (block : Block)
      : Decidable (blockCtorKind.CanRepresent block) :=
    let { tag := ctorTag, shape } := blockCtorKind
    let { tag, contents } := block
    if tagsAgree : ctorTag = tag then
      match
        BlockConstructorKind.decideCanRepresentContents
          shape.decideCanRepresent tag rfl contents
      with
      | .isTrue canRepresent => .isTrue (tagsAgree ▸ canRepresent)
      | .isFalse can'tRepresent =>
        .isFalse fun canRepresent => can'tRepresent (tagsAgree ▸ canRepresent)
    else
      .isFalse fun canRepresent => tagsAgree canRepresent.tagsAgree

  def BlockConstructorShape.decideCanRepresent
      (shape : BlockConstructorShape)
      (values : List Value)
      : Decidable (shape.CanRepresent values) :=
    match shape with
    | .undetermined => .isTrue .undetermined
    | .uniform valueKinds =>
      match ValueKind.decideAllCanRepresent valueKinds values with
      | .isTrue valueKindsCanRepresentValues =>
        .isTrue (.uniform valueKindsCanRepresentValues)
      | .isFalse valueKindsCan'tRepresentValues =>
        .isFalse fun
          | .uniform valueKindsCanRepresentValues =>
            valueKindsCan'tRepresentValues valueKindsCanRepresentValues

  def ValueKind.decideAllCanRepresent
      (valueKinds : List ValueKind)
      (values : List Value)
      : Decidable (valueKinds.ForAllPairs ValueKind.CanRepresent values) :=
    match valueKinds, values with
    | [], [] => .isTrue .nil
    | valueKind :: valueKinds, value :: values =>
      List.decideForAllPairsCons
        (valueKind.decideCanRepresent value)
        (ValueKind.decideAllCanRepresent valueKinds values)
    | [], _ :: _ | _ :: _, [] => .isFalse nofun
end

attribute [reducible]
  ValueKind.decideCanRepresent
  NonNullValueKind.decideCanRepresent
  BlockConstructorKind.decideCanRepresent
  BlockConstructorShape.decideCanRepresent

attribute [instance]
  ValueKind.decideCanRepresent
  NonNullValueKind.decideCanRepresent
  BlockConstructorKind.decideCanRepresent
  BlockConstructorShape.decideCanRepresent

instance Layout.decideCanRepresent (layout : Layout) (value : Value)
    : Decidable (layout.CanRepresent value) :=
  match layout with
  | .top => .isTrue .top
  | .value valueKind =>
    match valueKind.decideCanRepresent value with
    | .isTrue valueKindCanRepresentValue =>
      .isTrue (.value valueKindCanRepresentValue)
    | .isFalse valueKindCan'tRepresentValue =>
      .isFalse fun impossible => by
        cases impossible with
        | value valueKindCanRepresentValue =>
          exact valueKindCan'tRepresentValue valueKindCanRepresentValue
  | .void =>
    match value with
    | .unboxed 0 nil => .isTrue .void
    | .unboxed (.succ _) _ | .block _ | .immediate _ | .null => .isFalse nofun

@[simp]
def Nullability.subsumes : Nullability → Nullability → Bool
  | .nonNull, _ | .nullable, .nullable => true
  | .nullable, .nonNull => false

@[simp]
def NonNullValueKind.subsumes : NonNullValueKind → NonNullValueKind → Bool
  | .immediate, .immediate
  | .immediate, .generalValue
  | .generalValue, .generalValue
  | .variant _ _, .generalValue => true
  | _, _ => false

@[simp]
def ValueKind.subsumes (sub super : ValueKind) : Bool :=
  sub.nullability.subsumes super.nullability &&
  sub.nonNull.subsumes super.nonNull

@[simp]
def Layout.subsumes : Layout → Layout → Bool
  | _, .top => true
  | .value sub, .value super => sub.subsumes super
  | .void, .void => true
  | _, _ => false

@[simp]
def TypeParameterLayout.subsumes (sub super : TypeParameterLayout) : Bool :=
  match super with
  | .layoutPolymorphic => true
  | .fixedLayout super =>
    match sub with
    | .fixedLayout sub => sub.subsumes super
    | .layoutPolymorphic => false

theorem NonNullValueKind.subsumes.canRepresent {sub super : NonNullValueKind}
    (subsumes : sub.subsumes super = true) {value : Value}
    (representable : sub.CanRepresent value)
    : super.CanRepresent value := by
  cases representable <;> cases super <;> simp at subsumes
  all_goals first
    | exact .generalValueBlock
    | exact .generalValueImmediate
    | exact .immediate

theorem ValueKind.subsumes.canRepresent {sub super : ValueKind}
    (subsumes : sub.subsumes super = true) {value : Value}
    (representable : sub.CanRepresent value)
    : super.CanRepresent value := by
  obtain ⟨superNonNull, superNullability⟩ := super
  simp only [ValueKind.subsumes, Bool.and_eq_true] at subsumes
  obtain ⟨nullabilitySubsumes, nonNullSubsumes⟩ := subsumes
  cases representable with
  | null => cases superNullability <;> simp at nullabilitySubsumes; exact .null
  | nonNull representable =>
    exact .nonNull (NonNullValueKind.subsumes.canRepresent nonNullSubsumes representable)

theorem Layout.subsumes.canRepresent {sub super : Layout}
    (subsumes : sub.subsumes super = true) {value : Value}
    (representable : sub.CanRepresent value)
    : super.CanRepresent value := by
  cases representable <;> cases super <;> simp at subsumes
  case value.top | top.top | void.top => exact .top
  case value.value representable _ =>
    exact .value
      (ValueKind.subsumes.canRepresent (by simpa using subsumes) representable)
  case void.void => exact .void

structure ValueInLayout : Type where
  layout : Layout
  value : Value
  layoutCanRepresentValue : layout.CanRepresent value

inductive LawClause (ValType : Type u) : Type u where
  | evaluatesToTrue (condition : Expr)
  | comparesEqual (typeOfLhsAndRhs : ValType) (lhs rhs : Expr)

namespace GenericOverFunctorParameters

mutual
  variable (FunctorParameter : Type)
    (AbstractTypeConstructor
      : (params : List TypeParameterLayout) → (result : TypeParameterLayout) →
        Type u)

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
    params : List TypeParameterLayout
    manifest : TypeManifest params

  inductive TypeManifest : (params : List TypeParameterLayout) → Type u where
    | abstract (layout : TypeParameterLayout) {params}
        (abstractType : AbstractTypeConstructor params layout)
        : TypeManifest params
    | variant {params} (layout : TypeParameterLayout) (nConstants : Nat)
        (blockFields : List (List ValType)) : TypeManifest params
    | manifest {params} (definition : ValType) : TypeManifest params

  inductive ValType : Type u where
    | arrow (domain : ValType) (codomain : ValType)
    | constr (constructor : TypeConstr) (args : List ValType)
    | firstClassModule (signature : ModuleType)
    | object
        (methodNames : List String)
        (methodTypes : List ValType)
        (rest : Option ValType)
    | poly (layout : TypeParameterLayout) (body : ValType)
    | product (components : List ValType)
    | quote (body : ValType)
    | var (deBruijn : Nat)

  inductive TypeConstr : Type u where
    | inModule (within : ModulePath) (index : Nat)
    | predef (predef : PredefinedType)

  structure LawDecl : Type u where
    flag : LawFlag
    typeParameterLayouts : List TypeParameterLayout
    params : List ValType
    assumptions : List (LawClause ValType)
    conclusion : LawClause ValType
end

end GenericOverFunctorParameters

/-- Sentinel used to denote that abstract types are left undefined. -/
inductive Parametric (params : List TypeParameterLayout) (result : TypeParameterLayout)
    : Type 0 where
  | parametric

inductive FunctorParameter where
  | generative
  | applicative (parameter : GenericOverFunctorParameters.ModuleType FunctorParameter Parametric)

abbrev ModuleType := GenericOverFunctorParameters.ModuleType FunctorParameter
namespace ModuleType
export GenericOverFunctorParameters.ModuleType (functor signature)
end ModuleType

abbrev ModuleItemAbsentAtRuntime := GenericOverFunctorParameters.ModuleItemAbsentAtRuntime FunctorParameter
abbrev ModuleItemPresentAtRuntime := GenericOverFunctorParameters.ModuleItemPresentAtRuntime FunctorParameter
abbrev TypeDecl := GenericOverFunctorParameters.TypeDecl FunctorParameter
abbrev TypeManifest := GenericOverFunctorParameters.TypeManifest FunctorParameter
abbrev ValType := GenericOverFunctorParameters.ValType FunctorParameter
abbrev TypeConstr := GenericOverFunctorParameters.TypeConstr FunctorParameter
abbrev LawDecl := GenericOverFunctorParameters.LawDecl FunctorParameter

mutual
  variable
    {AbstractTypeConstructor
      : (params : List TypeParameterLayout) → (result : TypeParameterLayout) →
        Type u}

  @[simp]
  def GenericOverFunctorParameters.ModuleType.parameterize
      : ModuleType AbstractTypeConstructor -> ModuleType Parametric
    | .signature absent present =>
      .signature
        (absent.map (·.parameterize))
        (present.map (·.parameterize))
    | .functor parameter result =>
      .functor parameter result.parameterize

  @[simp]
  def GenericOverFunctorParameters.ModuleItemAbsentAtRuntime.parameterize
      : ModuleItemAbsentAtRuntime AbstractTypeConstructor ->
        ModuleItemAbsentAtRuntime Parametric
    | .law decl => .law decl.parameterize
    | .typeDecl decl => .typeDecl decl.parameterize
    | .erased => .erased

  @[simp]
  def GenericOverFunctorParameters.LawDecl.parameterize
      : LawDecl AbstractTypeConstructor -> LawDecl Parametric
    | { flag, typeParameterLayouts, params, assumptions, conclusion } =>
      { flag
      , typeParameterLayouts
      , params := params.map (·.parameterize)
      , assumptions := assumptions.map (·.parameterize)
      , conclusion := conclusion.parameterize
      }

  @[simp]
  def LawClause.parameterize
      : LawClause (ValType AbstractTypeConstructor) ->
        LawClause (ValType Parametric)
    | .evaluatesToTrue condition => .evaluatesToTrue condition
    | .comparesEqual typeOfLhsAndRhs lhs rhs =>
      .comparesEqual typeOfLhsAndRhs.parameterize lhs rhs

  @[simp]
  def GenericOverFunctorParameters.ModuleItemPresentAtRuntime.parameterize
      : ModuleItemPresentAtRuntime AbstractTypeConstructor ->
      ModuleItemPresentAtRuntime Parametric
    | .typeExtension => .typeExtension
    | .mod moduleType => .mod moduleType.parameterize
    | .val valType => .val valType.parameterize

  @[simp]
  def GenericOverFunctorParameters.TypeDecl.parameterize
      : TypeDecl AbstractTypeConstructor -> TypeDecl Parametric
    | { params, manifest } => { params, manifest := manifest.parameterize }

  @[simp]
  def GenericOverFunctorParameters.TypeManifest.parameterize {params}
      : TypeManifest AbstractTypeConstructor params ->
        TypeManifest Parametric params
    | .abstract layout _ => .abstract layout .parametric
    | .variant layout nConstants blocks =>
      .variant layout nConstants (blocks.map (·.parameterize))
    | .manifest definition => .manifest definition.parameterize

  @[simp]
  def _root_.List.parameterize
      (fields : List (ValType AbstractTypeConstructor))
      : List (ValType Parametric) :=
    fields.map (·.parameterize)

  @[simp]
  def GenericOverFunctorParameters.ValType.parameterize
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
    | .poly layout body => .poly layout body.parameterize
    | .product components => .product (components.map (·.parameterize))
    | .quote body => .quote body.parameterize
    | .var deBruijn => .var deBruijn

  @[simp]
  def GenericOverFunctorParameters.TypeConstr.parameterize
      : TypeConstr AbstractTypeConstructor -> TypeConstr Parametric
    | .inModule within index => .inModule within index
    | .predef predef => .predef predef
end

abbrev ModuleType.parameterize := @GenericOverFunctorParameters.ModuleType.parameterize

instance : Inhabited Expr where
  default :=
    .compilationUnit
      "This is the default `Expr` from its `Inhabited Expr` instance."

@[simp]
abbrev Expr.imm (n : Nat) : Expr := .val (.immediate ⟨BitVec.ofNat 63 n⟩)

@[simp]
abbrev Expr.cons (head tail : Expr) : Expr :=
  .apply (.apply (.primitive (.makeBlock .immutable 2 0)) head) tail

@[simp]
abbrev Value.closure (layout : Layout) (body : Expr) : Value :=
  .block (.noMutableFields { tag := 247, contents := .closure layout body })

@[simp]
abbrev Value.tagZeroImmutableBlock (fields : List Value) : Value :=
  .block (.noMutableFields { tag := 0, contents := .values fields })

mutual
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
    | .function layout body =>
      .function layout (body.substituteExpr replacement deBruijn.succ)
    | .letBinding layout bound body =>
      .letBinding
        layout
        (bound.substituteExpr replacement deBruijn)
        (body.substituteExpr replacement deBruijn.succ)
    | .letRec bindings body =>
      .letRec
        (Expr.substituteExprInAll bindings replacement
          (deBruijn + bindings.length))
        (body.substituteExpr replacement (deBruijn + bindings.length))
    | .mutableLet bound body =>
      .mutableLet
        (bound.substituteExpr replacement deBruijn)
        (body.substituteExpr replacement deBruijn.succ)
    | .mutableVar index =>
      .mutableVar (if index < deBruijn then index else index - 1)
    | .predefException name => .predefException name
    | .primitive p => .primitive p
    | .scalarOperation operation =>
      .scalarOperation (operation.substituteExpr replacement deBruijn)
    | .send kind method object args =>
      .send kind
        (method.substituteExpr replacement deBruijn)
        (object.substituteExpr replacement deBruijn)
        (Expr.substituteExprInAll args replacement deBruijn)
    | .staticCatch body nParams handler =>
      .staticCatch
        (body.substituteExpr replacement deBruijn)
        nParams
        (handler.substituteExpr replacement (deBruijn + nParams))
    | .staticRaise label args =>
      .staticRaise label (Expr.substituteExprInAll args replacement deBruijn)
    | .stringSwitch scrutinee cases default =>
      .stringSwitch
        (scrutinee.substituteExpr replacement deBruijn)
        (StringSwitchCase.substituteExprInAll cases replacement deBruijn)
        (Expr.substituteExprInOption default replacement deBruijn)
    | .switch scrutinee nImmediates nBlocks immediates blocks failAction =>
      .switch
        (scrutinee.substituteExpr replacement deBruijn)
        nImmediates
        nBlocks
        (ImmediateSwitchCase.substituteExprInAll immediates replacement deBruijn)
        (BlockSwitchCase.substituteExprInAll blocks replacement deBruijn)
        (Expr.substituteExprInOption failAction replacement deBruijn)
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
  termination_by structural container

  @[simp]
  def ScalarOperation.substituteExpr
      (operation : ScalarOperation)
      (replacement : Expr)
      (deBruijn : Nat)
      : ScalarOperation :=
    match operation with
    | .cast source destination arg =>
      .cast source destination (arg.substituteExpr replacement deBruijn)
    | .unary width operation arg =>
      .unary width operation (arg.substituteExpr replacement deBruijn)
    | .binary width operation lhs rhs =>
      .binary width operation
        (lhs.substituteExpr replacement deBruijn)
        (rhs.substituteExpr replacement deBruijn)
    | .floatUnary width operation arg =>
      .floatUnary width operation (arg.substituteExpr replacement deBruijn)
    | .floatBinary width operation lhs rhs =>
      .floatBinary width operation
        (lhs.substituteExpr replacement deBruijn)
        (rhs.substituteExpr replacement deBruijn)
  termination_by structural operation

  @[simp]
  def Expr.substituteExprInAll
      : List Expr → Expr → Nat → List Expr
    | [], _, _ => []
    | container :: containers, replacement, deBruijn =>
      container.substituteExpr replacement deBruijn ::
        Expr.substituteExprInAll containers replacement deBruijn
  termination_by structural containers _ _ => containers

  @[simp]
  def Expr.substituteExprInOption
      : Option Expr → Expr → Nat → Option Expr
    | .none, _, _ => .none
    | .some container, replacement, deBruijn =>
      .some (container.substituteExpr replacement deBruijn)
  termination_by structural container _ _ => container

  @[simp]
  def ImmediateSwitchCase.substituteExprInAll
      : List ImmediateSwitchCase → Expr → Nat → List ImmediateSwitchCase
    | [], _, _ => []
    | { immediate, body } :: cases, replacement, deBruijn =>
      { immediate, body := body.substituteExpr replacement deBruijn } ::
        ImmediateSwitchCase.substituteExprInAll cases replacement deBruijn
  termination_by structural cases _ _ => cases

  @[simp]
  def BlockSwitchCase.substituteExprInAll
      : List BlockSwitchCase → Expr → Nat → List BlockSwitchCase
    | [], _, _ => []
    | { tag, body } :: cases, replacement, deBruijn =>
      { tag, body := body.substituteExpr replacement deBruijn } ::
        BlockSwitchCase.substituteExprInAll cases replacement deBruijn
  termination_by structural cases _ _ => cases

  @[simp]
  def StringSwitchCase.substituteExprInAll
      : List StringSwitchCase → Expr → Nat → List StringSwitchCase
    | [], _, _ => []
    | { bytes, body } :: cases, replacement, deBruijn =>
      { bytes, body := body.substituteExpr replacement deBruijn } ::
        StringSwitchCase.substituteExprInAll cases replacement deBruijn
  termination_by structural cases _ _ => cases
end

@[simp]
def Expr.substitute {layout : Layout}
    (replacement : Value)
    (_layoutCanRepresentReplacement : layout.CanRepresent replacement)
    (deBruijn : Nat := 0)
    : Expr → Expr :=
  (·.substituteExpr (deBruijn := deBruijn) (.val replacement))

@[simp]
def Expr.substituteAll (replacements : List ValueInLayout) : Expr → Expr :=
  replacements.foldr
    (fun { value, layoutCanRepresentValue, .. } acc =>
      acc.substitute value layoutCanRepresentValue)

@[simp]
def LawClause.mapSides {Ty : Type u} (onLhs onRhs : Expr → Expr)
    : LawClause Ty → LawClause Ty
  | .evaluatesToTrue condition => .evaluatesToTrue (onLhs condition)
  | .comparesEqual typeOfLhsAndRhs lhs rhs =>
    .comparesEqual typeOfLhsAndRhs (onLhs lhs) (onRhs rhs)

@[simp]
abbrev LawClause.mapExprs {Ty : Type u} (f : Expr → Expr)
    : LawClause Ty → LawClause Ty :=
  mapSides f f

mutual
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
    | .function layout body =>
      .function layout (body.substituteCompilationUnits! dependencies)
    | .letBinding layout bound body =>
      .letBinding
        layout
        (bound.substituteCompilationUnits! dependencies)
        (body.substituteCompilationUnits! dependencies)
    | .letRec bindings body =>
      .letRec
        (Expr.substituteCompilationUnitsInAll! dependencies bindings)
        (body.substituteCompilationUnits! dependencies)
    | .mutableLet bound body =>
      .mutableLet
        (bound.substituteCompilationUnits! dependencies)
        (body.substituteCompilationUnits! dependencies)
    | .mutableVar index => .mutableVar index
    | .predefException name => .predefException name
    | .primitive p => .primitive p
    | .scalarOperation operation =>
      .scalarOperation (operation.substituteCompilationUnits! dependencies)
    | .send kind method object args =>
      .send kind
        (method.substituteCompilationUnits! dependencies)
        (object.substituteCompilationUnits! dependencies)
        (Expr.substituteCompilationUnitsInAll! dependencies args)
    | .staticCatch body nParams handler =>
      .staticCatch
        (body.substituteCompilationUnits! dependencies)
        nParams
        (handler.substituteCompilationUnits! dependencies)
    | .staticRaise label args =>
      .staticRaise label
        (Expr.substituteCompilationUnitsInAll! dependencies args)
    | .stringSwitch scrutinee cases default =>
      .stringSwitch
        (scrutinee.substituteCompilationUnits! dependencies)
        (StringSwitchCase.substituteCompilationUnitsInAll! dependencies cases)
        (Expr.substituteCompilationUnitsInOption! dependencies default)
    | .switch scrutinee nImmediates nBlocks immediates blocks failAction =>
      .switch
        (scrutinee.substituteCompilationUnits! dependencies)
        nImmediates
        nBlocks
        (ImmediateSwitchCase.substituteCompilationUnitsInAll!
          dependencies immediates)
        (BlockSwitchCase.substituteCompilationUnitsInAll! dependencies blocks)
        (Expr.substituteCompilationUnitsInOption! dependencies failAction)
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
  termination_by structural expr => expr

  @[simp]
  def ScalarOperation.substituteCompilationUnits!
      (dependencies : List (String × Value))
      : ScalarOperation → ScalarOperation
    | .cast source destination arg =>
      .cast source destination (arg.substituteCompilationUnits! dependencies)
    | .unary width operation arg =>
      .unary width operation (arg.substituteCompilationUnits! dependencies)
    | .binary width operation lhs rhs =>
      .binary width operation
        (lhs.substituteCompilationUnits! dependencies)
        (rhs.substituteCompilationUnits! dependencies)
    | .floatUnary width operation arg =>
      .floatUnary width operation
        (arg.substituteCompilationUnits! dependencies)
    | .floatBinary width operation lhs rhs =>
      .floatBinary width operation
        (lhs.substituteCompilationUnits! dependencies)
        (rhs.substituteCompilationUnits! dependencies)
  termination_by structural operation => operation

  @[simp]
  def Expr.substituteCompilationUnitsInAll!
      (dependencies : List (String × Value))
      : List Expr → List Expr
    | [] => []
    | expr :: exprs =>
      expr.substituteCompilationUnits! dependencies ::
        Expr.substituteCompilationUnitsInAll! dependencies exprs
  termination_by structural exprs => exprs

  @[simp]
  def Expr.substituteCompilationUnitsInOption!
      (dependencies : List (String × Value))
      : Option Expr → Option Expr
    | .none => .none
    | .some expr => .some (expr.substituteCompilationUnits! dependencies)
  termination_by structural expr => expr

  @[simp]
  def ImmediateSwitchCase.substituteCompilationUnitsInAll!
      (dependencies : List (String × Value))
      : List ImmediateSwitchCase → List ImmediateSwitchCase
    | [] => []
    | { immediate, body } :: cases =>
      { immediate, body := body.substituteCompilationUnits! dependencies } ::
        ImmediateSwitchCase.substituteCompilationUnitsInAll! dependencies cases
  termination_by structural cases => cases

  @[simp]
  def BlockSwitchCase.substituteCompilationUnitsInAll!
      (dependencies : List (String × Value))
      : List BlockSwitchCase → List BlockSwitchCase
    | [] => []
    | { tag, body } :: cases =>
      { tag, body := body.substituteCompilationUnits! dependencies } ::
        BlockSwitchCase.substituteCompilationUnitsInAll! dependencies cases
  termination_by structural cases => cases

  @[simp]
  def StringSwitchCase.substituteCompilationUnitsInAll!
      (dependencies : List (String × Value))
      : List StringSwitchCase → List StringSwitchCase
    | [] => []
    | { bytes, body } :: cases =>
      { bytes, body := body.substituteCompilationUnits! dependencies } ::
        StringSwitchCase.substituteCompilationUnitsInAll! dependencies cases
  termination_by structural cases => cases
end

@[simp]
def Expr.unrollRecursiveBindings (bindings : List Expr) (body : Expr) : Expr :=
  bindings.foldr
    (fun binding body => body.substituteExpr (.letRec bindings binding))
    body

attribute [pp_nodot]
  -- ValType
  GenericOverFunctorParameters.ValType.arrow
  GenericOverFunctorParameters.ValType.constr
  GenericOverFunctorParameters.ValType.firstClassModule
  GenericOverFunctorParameters.ValType.object
  GenericOverFunctorParameters.ValType.poly
  GenericOverFunctorParameters.ValType.product
  GenericOverFunctorParameters.ValType.quote
  GenericOverFunctorParameters.ValType.var
  -- Expr
  Expr.apply Expr.assign Expr.compilationUnit Expr.field Expr.forLoop
  Expr.function Expr.letBinding Expr.letRec Expr.mutableLet Expr.mutableVar
  Expr.predefException Expr.primitive Expr.scalarOperation Expr.staticCatch
  Expr.send Expr.staticRaise Expr.stringSwitch Expr.switch Expr.tryWith Expr.val
  Expr.var Expr.whileLoop
  -- ModulePath
  ModulePath.apply ModulePath.compilationUnit ModulePath.inContext
  ModulePath.submodule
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
