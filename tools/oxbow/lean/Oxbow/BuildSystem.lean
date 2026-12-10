import Lean
import Oxbow.SemanticTypes

open Oxbow.Model Lean Elab Command

instance {n : Nat} : Lean.FromJson (Fin n) where
  fromJson? json := do
    let natFromJson : Nat ← Lean.FromJson.fromJson? json
    if lt : natFromJson < n
    then pure (Fin.mk natFromJson lt)
    else throw s!"{n} must be less than {n}"

def BitVec.ofInt? {width : Nat} (i : Int)
    : Except String (BitVec width.succ) := do
  if -2^width ≤ i ∧ i < 2^width
  then return BitVec.ofInt width.succ i
  else throw s!"{i} (signed) does not fit into {width.succ} bits"

def BitVec.signedFromJson? {n : Nat}
    (json : Json)
    : Except String (BitVec n.succ) :=
  Lean.FromJson.fromJson? json >>= BitVec.ofInt?

def BitVec.unsignedFromJson? {n : Nat}
    (json : Json)
    : Except String (BitVec n) :=
  BitVec.ofFin <$> Lean.FromJson.fromJson? json

/-
instance {bitWidth : Nat} : Lean.FromJson (BitVec bitWidth) where
  fromJson? json := BitVec.ofFin <$> Lean.FromJson.fromJson? json
-/

instance {bitWidth : Nat} : Lean.FromJson (BitVec bitWidth) where
  fromJson? :=
    match bitWidth with
    | .zero => BitVec.unsignedFromJson?
    | .succ _ => BitVec.signedFromJson?

instance : Lean.FromJson UInt8 where
  fromJson? json := UInt8.ofBitVec <$> BitVec.unsignedFromJson? json

def Lean.Expr.mkList (type : Lean.Expr) : List Lean.Expr → Lean.Expr
  | [] => mkApp (mkConst ``List.nil [.zero]) type
  | x :: xs => mkApp3 (mkConst ``List.cons [.zero]) type x (mkList type xs)

def Lean.Expr.mkOption (type : Lean.Expr) : Option Lean.Expr → Lean.Expr
  | .none => mkApp (mkConst ``Option.none [.zero]) type
  | .some x => mkApp2 (mkConst ``Option.some [.zero]) type x

namespace Oxbow.BuildSystem

deriving instance Lean.FromJson, Lean.ToExpr, Repr for PredefinedType

deriving instance Repr for ModulePath

def parametric (name : Name) : Lean.Expr :=
  mkApp2 (mkConst name [.zero]) (mkConst ``Model.FunctorParameter)
    (mkConst ``Model.Parametric)

deriving instance Lean.FromJson, Lean.ToExpr, Repr for IntegralWidth
deriving instance Lean.FromJson, Lean.ToExpr, Repr for UnaryScalarOperation
deriving instance Lean.FromJson, Lean.ToExpr, Repr for Signedness
deriving instance Lean.FromJson, Lean.ToExpr, Repr for
  IntegralBinaryScalarOperation
deriving instance Lean.FromJson, Lean.ToExpr, Repr for ShiftOperation
deriving instance Lean.FromJson, Lean.ToExpr, Repr for IntegerComparison
deriving instance Lean.FromJson, Lean.ToExpr, Repr for BinaryScalarOperation
deriving instance Lean.FromJson, Lean.ToExpr, Repr for FloatWidth
deriving instance Lean.FromJson, Lean.ToExpr, Repr for ScalarWidth
deriving instance Lean.FromJson, Lean.ToExpr, Repr for FloatUnaryOperation
deriving instance Lean.FromJson, Lean.ToExpr, Repr for FloatArithmetic
deriving instance Lean.FromJson, Lean.ToExpr, Repr for FloatComparison
deriving instance Lean.FromJson, Lean.ToExpr, Repr for
  FloatBinaryScalarOperation
deriving instance Lean.FromJson, Lean.ToExpr, Repr for Immediate
deriving instance Lean.FromJson, Lean.ToExpr, Repr for BlockKind
deriving instance Lean.FromJson, Lean.ToExpr, Repr for Mutability
deriving instance Lean.FromJson, Lean.ToExpr, Repr for LazyBlockTag
deriving instance Lean.FromJson, Lean.ToExpr, Repr for CompileTimeConstant
deriving instance Lean.FromJson, Lean.ToExpr, Repr for LoadStoreContainer
deriving instance Lean.FromJson, Lean.ToExpr, Repr for Primitive
deriving instance Lean.FromJson, Lean.ToExpr, Repr for MethodKind
deriving instance Lean.FromJson, Lean.ToExpr, Repr for CustomOperations
deriving instance Lean.FromJson, Lean.ToExpr, Repr for Direction
deriving instance Lean.FromJson, Lean.ToExpr, Repr for Nullability
deriving instance Lean.FromJson, Lean.ToExpr, Repr for ArrayKind
deriving instance Lean.FromJson, Lean.ToExpr, Repr for BitWidth32Or64
deriving instance Lean.FromJson, Lean.ToExpr, Repr for BitWidth32Or64OrNative
deriving instance Lean.FromJson, Lean.ToExpr, Repr for
  ValueKind, NonNullValueKind, BlockConstructorKind, BlockConstructorShape
deriving instance Lean.FromJson, Lean.ToExpr, Repr for Layout
deriving instance Lean.FromJson, Lean.ToExpr, Repr for TypeParameterLayout
deriving instance Lean.FromJson, Lean.ToExpr, Repr for LawFlag

deriving instance Repr for
  Model.Expr, Value, Indirection, Block, BlockContents, ScalarOperation,
  ImmediateSwitchCase, BlockSwitchCase, StringSwitchCase

structure Named (Item : Type) : Type where
  kind : String
  name : String
  item : Item
deriving FromJson

-- TODO: remove when https://github.com/leanprover/lean4/pull/14959 is merged
namespace WorkaroundForPr14959
  section Binder
    variable (ValType : Type)
    structure Binder : Type where
      nameOrAnonymous : Option String
      layout : Layout
      typeOrUnknown : Option ValType
    deriving FromJson
  end Binder

  section Bound
    variable (Expr ValType : Type)
    structure Bound : Type where
      binder : Binder ValType
      value : Expr
    deriving FromJson
  end Bound

  section Expr
    variable
      (BlockSwitchCase Binder Bound ImmediateSwitchCase
        ScalarOperation StringSwitchCase Value : Type)
    inductive Expr : Type where
      | apply (func : Expr) (arg : Expr)
      | assign (deBruijn : Nat) (value : Expr)
      | field (indexInto : Expr) (index : Nat)
      | forLoop
          (start : Expr) (stop : Expr) (direction : Direction) (body : Expr)
      | function (parameter : Binder) (body : Expr)
      | letBinding (bound : Bound) (body : Expr)
      | letRec (bindings : List Bound) (body : Expr)
      | mutableLet (bound : Bound) (body : Expr)
      | mutableVar (deBruijn : Nat)
      | predefException (name : String)
      | primitive (primitive : Primitive)
      | scalarOperation (operation : ScalarOperation)
      | send
          (kind : MethodKind)
          (method : Expr)
          (object : Expr)
          (args : List Expr)
      | staticCatch
          (body : Expr) (parameters : List Binder) (handler : Expr)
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
      | compilationUnit (name : String)
      | tryWith (body : Expr) (handler : Expr)
      | val (value : Value)
      | var (deBruijn : Nat)
      | whileLoop (condition : Expr) (body : Expr)
    deriving FromJson
  end Expr

  def Expr.toTerm? (dependencyNames : List String)
      : Expr
          Lean.Expr
          (Binder Lean.Expr)
          (Bound Lean.Expr Lean.Expr)
          Lean.Expr
          Lean.Expr
          Lean.Expr
          Lean.Expr →
        Except String Lean.Expr
    | .apply func arg => do
      let func ← func.toTerm? dependencyNames
      let arg ← arg.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.Expr.apply) func arg)
    | .assign deBruijn value => do
      let value ← value.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.Expr.assign) (toExpr deBruijn) value)
    | .field within index => do
      let within ← within.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.Expr.field) within (toExpr index))
    | .forLoop start stop direction body => do
      let start ← start.toTerm? dependencyNames
      let stop ← stop.toTerm? dependencyNames
      let body ← body.toTerm? dependencyNames
      mkApp4 (mkConst ``Model.Expr.forLoop) start stop (toExpr direction) body
      |> pure
    | .function parameter body => do
      let body ← body.toTerm? dependencyNames
      mkApp2 (mkConst ``Model.Expr.function) (toExpr parameter.layout) body
      |> pure
    | .letBinding bound body => do
      let body ← body.toTerm? dependencyNames
      mkApp3 (mkConst ``Model.Expr.letBinding)
        (toExpr bound.binder.layout) bound.value body
      |> pure
    | .letRec bindings body => do
      let body ← body.toTerm? dependencyNames
      mkApp2 (mkConst ``Model.Expr.letRec)
        (Lean.Expr.mkList (mkConst ``Model.Expr) (bindings.map (·.value)))
        body
      |> pure
    | .mutableLet bound body => do
      let body ← body.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.Expr.mutableLet) bound.value body)
    | .mutableVar deBruijn =>
      pure (mkApp (mkConst ``Model.Expr.mutableVar) (toExpr deBruijn))
    | .predefException name =>
      pure (mkApp (mkConst ``Model.Expr.predefException) (toExpr name))
    | .primitive p => pure (mkApp (mkConst ``Model.Expr.primitive) (toExpr p))
    | .scalarOperation operation =>
      pure (mkApp (mkConst ``Model.Expr.scalarOperation) operation)
    | .send kind method object args => do
      let method ← method.toTerm? dependencyNames
      let object ← object.toTerm? dependencyNames
      let args ← args.mapM (·.toTerm? dependencyNames)
      mkApp4 (mkConst ``Model.Expr.send) (toExpr kind) method object
        (Lean.Expr.mkList (mkConst ``Model.Expr) args)
      |> pure
    | .staticCatch body parameters handler => do
      let body ← body.toTerm? dependencyNames
      let handler ← handler.toTerm? dependencyNames
      mkApp3 (mkConst ``Model.Expr.staticCatch)
        body (toExpr parameters.length) handler
      |> pure
    | .staticRaise label args => do
      let args ← args.mapM (·.toTerm? dependencyNames)
      mkApp2 (mkConst ``Model.Expr.staticRaise) (toExpr label)
        (Lean.Expr.mkList (mkConst ``Model.Expr) args)
      |> pure
    | .stringSwitch scrutinee cases default => do
      let scrutinee ← scrutinee.toTerm? dependencyNames
      let default ← match default with
        | .none => pure .none
        | .some default => .some <$> default.toTerm? dependencyNames
      mkApp3 (mkConst ``Model.Expr.stringSwitch)
        scrutinee
        (Lean.Expr.mkList (mkConst ``Model.StringSwitchCase) cases)
        (Lean.Expr.mkOption (mkConst ``Model.Expr) default)
      |> pure
    | .switch scrutinee nImmediates nBlocks immediates blocks failAction => do
      let scrutinee ← scrutinee.toTerm? dependencyNames
      let failAction ← match failAction with
        | .none => pure .none
        | .some failAction => .some <$> failAction.toTerm? dependencyNames
      mkAppN (mkConst ``Model.Expr.switch)
        #[ scrutinee
         , toExpr nImmediates
         , toExpr nBlocks
         , Lean.Expr.mkList (mkConst ``Model.ImmediateSwitchCase) immediates
         , Lean.Expr.mkList (mkConst ``Model.BlockSwitchCase) blocks
         , Lean.Expr.mkOption (mkConst ``Model.Expr) failAction
         ]
      |> pure
    | .compilationUnit name => do
      unless dependencyNames.contains name do
        throw s!"couldn't find a dependency called `{name}`"
      pure (mkApp (mkConst ``Model.Expr.compilationUnit) (toExpr name))
    | .tryWith body handler => do
      let body ← body.toTerm? dependencyNames
      let handler ← handler.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.Expr.tryWith) body handler)
    | .val value => pure (mkApp (mkConst ``Model.Expr.val) value)
    | .var deBruijn => pure (mkApp (mkConst ``Model.Expr.var) (toExpr deBruijn))
    | .whileLoop condition body => do
      let condition ← condition.toTerm? dependencyNames
      let body ← body.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.Expr.whileLoop) condition body)

  section Value
    variable (Indirection : Type)
    inductive Value : Type where
      | block (indirection : Indirection)
      | immediate (imm : Immediate)
      | null
      | unboxed (bitWidth : Nat) (bits : BitVec bitWidth)
    deriving FromJson
  end Value

  def Value.toTerm : Value Lean.Expr → Lean.Expr
    | .block indirection => mkApp (mkConst ``Model.Value.block) indirection
    | .immediate imm => mkApp (mkConst ``Model.Value.immediate) (toExpr imm)
    | .null => mkConst ``Model.Value.null
    | .unboxed bitWidth bits =>
      mkApp2 (mkConst ``Model.Value.unboxed) (toExpr bitWidth) (toExpr bits)

  section Indirection
    variable (Block : Type)
    inductive Indirection : Type where
      | noMutableFields (block : Block)
    deriving FromJson
  end Indirection

  def Indirection.toTerm : Indirection Lean.Expr → Lean.Expr
    | .noMutableFields block =>
      mkApp (mkConst ``Model.Indirection.noMutableFields) block

  section BlockContents
    variable (Expr Value : Type)
    inductive BlockContents : Type where
      | values (fields : List Value) : BlockContents
      | bytes (data : List UInt8) : BlockContents
      | closure (body : Expr) : BlockContents
      | custom (operations : CustomOperations) (payload : BitVec 64)
          : BlockContents
    deriving FromJson, Repr
  end BlockContents

  def BlockContents.toTerm? (kind : BlockKind)
      (contents : BlockContents Lean.Expr Lean.Expr)
      : Except String Lean.Expr :=
    match kind, contents with
    | .values, .values fields =>
      return mkApp (mkConst ``Model.BlockContents.values)
        (Lean.Expr.mkList (mkConst ``Model.Value) fields)
    | .bytes, .bytes data =>
      return mkApp (mkConst ``Model.BlockContents.bytes) (toExpr data)
    | .closure, .closure body =>
      return mkApp (mkConst ``Model.BlockContents.closure) body
    | .custom, .custom operations payload =>
      return mkApp2 (mkConst ``Model.BlockContents.custom)
        (toExpr operations) (toExpr payload)
    | .notYetSupported, _ => throw "block kind not yet supported"
    | _, _ => throw s!"block kind mismatch: {repr kind} ≠ {repr contents}"

  section Block
    variable (Expr Value : Type)
    structure Block : Type where
      tag : UInt8
      contents : BlockContents Expr Value
    deriving FromJson
  end Block

  def Block.toTerm? : Block Lean.Expr Lean.Expr → Except String Lean.Expr
    | { tag, contents } => do
      let contents ← contents.toTerm? (BlockKind.ofTag tag)
      return mkApp2 (mkConst ``Model.Block.mk) (toExpr tag) contents

  section ScalarOperation
    variable (Expr : Type)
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
    deriving FromJson
  end ScalarOperation

  def ScalarOperation.toTerm : ScalarOperation Lean.Expr → Lean.Expr
    | .cast source destination arg =>
      mkApp3 (mkConst ``Model.ScalarOperation.cast)
        (toExpr source) (toExpr destination) arg
    | .unary width operation arg =>
      mkApp3 (mkConst ``Model.ScalarOperation.unary)
        (toExpr width) (toExpr operation) arg
    | .binary width operation lhs rhs =>
      mkApp4 (mkConst ``Model.ScalarOperation.binary)
        (toExpr width) (toExpr operation) lhs rhs
    | .floatUnary width operation arg =>
      mkApp3 (mkConst ``Model.ScalarOperation.floatUnary)
        (toExpr width) (toExpr operation) arg
    | .floatBinary width operation lhs rhs =>
      mkApp4 (mkConst ``Model.ScalarOperation.floatBinary)
        (toExpr width) (toExpr operation) lhs rhs

  section ImmediateSwitchCase
    variable (Expr : Type)
    structure ImmediateSwitchCase : Type where
      immediate : Immediate
      body : Expr
    deriving FromJson
  end ImmediateSwitchCase

  def ImmediateSwitchCase.toTerm : ImmediateSwitchCase Lean.Expr → Lean.Expr
    | { immediate, body } =>
      mkApp2 (mkConst ``Model.ImmediateSwitchCase.mk) (toExpr immediate) body

  section BlockSwitchCase
    variable (Expr : Type)
    structure BlockSwitchCase : Type where
      tag : UInt8
      body : Expr
    deriving FromJson
  end BlockSwitchCase

  def BlockSwitchCase.toTerm : BlockSwitchCase Lean.Expr → Lean.Expr
    | { tag, body } =>
      mkApp2 (mkConst ``Model.BlockSwitchCase.mk) (toExpr tag) body

  section StringSwitchCase
    variable (Expr : Type)
    structure StringSwitchCase : Type where
      bytes : List UInt8
      body : Expr
    deriving FromJson
  end StringSwitchCase

  def StringSwitchCase.toTerm : StringSwitchCase Lean.Expr → Lean.Expr
    | { bytes, body } =>
      mkApp2 (mkConst ``Model.StringSwitchCase.mk) (toExpr bytes) body
end WorkaroundForPr14959

-- TODO: remove when https://github.com/leanprover/lean4/pull/14959 is merged
namespace WorkaroundForPr14959
  inductive ModulePath : Type where
    | apply (functor : ModulePath) (argument : ModulePath)
    | compilationUnit (name : String)
    | inContext (deBruijn : Nat)
    | submodule (within : ModulePath) (index : Nat)
  deriving FromJson

  def ModulePath.toTerm? (dependencyNames : List String)
      : ModulePath → Except String Lean.Expr
    | .apply functor argument => do
      let functor ← functor.toTerm? dependencyNames
      let argument ← argument.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.ModulePath.apply) functor argument)
    | .compilationUnit name => do
      unless dependencyNames.contains name do
        throw s!"couldn't find a dependency called `{name}`"
      pure (mkApp (mkConst ``Model.ModulePath.compilationUnit) (toExpr name))
    | .inContext deBruijn =>
      pure (mkApp (mkConst ``Model.ModulePath.inContext) (toExpr deBruijn))
    | .submodule within index => do
      let within ← within.toTerm? dependencyNames
      pure (mkApp2 (mkConst ``Model.ModulePath.submodule) within (toExpr index))

  inductive TypeConstr : Type where
    | inModule (within : ModulePath) (index : Nat)
    | predef (predef : PredefinedType)
  deriving FromJson

  def TypeConstr.toTerm? (dependencyNames : List String)
      : TypeConstr → Except String Lean.Expr
    | .inModule within index => do
      let within ← within.toTerm? dependencyNames
      pure (mkApp2 (parametric ``GenericOverFunctorParameters.TypeConstr.inModule) within (toExpr index))
    | .predef predefined =>
      pure (mkApp (parametric ``GenericOverFunctorParameters.TypeConstr.predef) (toExpr predefined))

  section ModuleType
    variable
      (FunctorParameter ModuleItemAbsentAtRuntime ModuleItemPresentAtRuntime
        : Type)
    inductive ModuleType : Type where
      | functor (parameter : FunctorParameter) (result : ModuleType)
      | signature
          (absent : List ModuleItemAbsentAtRuntime)
          (present : List ModuleItemPresentAtRuntime)
    deriving FromJson
  end ModuleType

  def ModuleType.toTerm
      : ModuleType Lean.Expr (Named Lean.Expr) (Named Lean.Expr) → Lean.Expr
    | .functor parameter result =>
      mkApp2 (parametric ``GenericOverFunctorParameters.ModuleType.functor) parameter result.toTerm
    | .signature absent present =>
      mkApp2 (parametric ``GenericOverFunctorParameters.ModuleType.signature)
        (Lean.Expr.mkList
          (parametric ``GenericOverFunctorParameters.ModuleItemAbsentAtRuntime)
          (absent.map (·.item)))
        (Lean.Expr.mkList
          (parametric ``GenericOverFunctorParameters.ModuleItemPresentAtRuntime)
          (present.map (·.item)))

  section FunctorParameter
    variable (ModuleType : Type)
    inductive FunctorParameter : Type where
      | generative
      | applicative (parameter : ModuleType)
    deriving FromJson
  end FunctorParameter

  def FunctorParameter.toTerm : FunctorParameter Lean.Expr → Lean.Expr
    | .generative => mkConst ``Model.FunctorParameter.generative
    | .applicative parameter =>
      mkApp (mkConst ``Model.FunctorParameter.applicative) parameter

  section ModuleItemAbsentAtRuntime
    variable (LawDecl TypeDecl : Type)
    inductive ModuleItemAbsentAtRuntime : Type where
      | law (decl : LawDecl)
      | typeDecl (decl : TypeDecl)
      | erased
    deriving FromJson
  end ModuleItemAbsentAtRuntime

  def ModuleItemAbsentAtRuntime.toTerm
      : ModuleItemAbsentAtRuntime Lean.Expr Lean.Expr → Lean.Expr
    | .law decl =>
      mkApp (parametric ``GenericOverFunctorParameters.ModuleItemAbsentAtRuntime.law) decl
    | .typeDecl decl =>
      mkApp (parametric ``GenericOverFunctorParameters.ModuleItemAbsentAtRuntime.typeDecl) decl
    | .erased => parametric ``GenericOverFunctorParameters.ModuleItemAbsentAtRuntime.erased

  section ModuleItemPresentAtRuntime
    variable (ModuleType ValType : Type)
    inductive ModuleItemPresentAtRuntime : Type where
      | mod (moduleType : ModuleType)
      | typeExtension
      | val (valType : ValType)
    deriving FromJson
  end ModuleItemPresentAtRuntime

  def ModuleItemPresentAtRuntime.toTerm
      : ModuleItemPresentAtRuntime Lean.Expr Lean.Expr → Lean.Expr
    | .mod moduleType =>
      mkApp (parametric ``GenericOverFunctorParameters.ModuleItemPresentAtRuntime.mod) moduleType
    | .typeExtension =>
      parametric ``GenericOverFunctorParameters.ModuleItemPresentAtRuntime.typeExtension
    | .val valType =>
      mkApp (parametric ``GenericOverFunctorParameters.ModuleItemPresentAtRuntime.val) valType

  section TypeDecl
    variable (ValType : Type)
    inductive TypeManifest : Type where
      | abstract (layout : TypeParameterLayout)
      | variant (layout : TypeParameterLayout) (nConstants : Nat)
          (blockFields : List (List ValType))
      | manifest (definition : ValType)
    deriving FromJson

    structure TypeDecl : Type where
      manifest : TypeManifest ValType
      params : List TypeParameterLayout
    deriving FromJson
  end TypeDecl

  def TypeDecl.toTerm : TypeDecl Lean.Expr → Lean.Expr
    | { manifest, params } =>
      let params := toExpr params
      let manifest := match manifest with
        | .abstract layout =>
          let layout := toExpr layout
          mkApp3
            (parametric ``GenericOverFunctorParameters.TypeManifest.abstract)
            layout
            params
            (mkApp2 (mkConst ``Model.Parametric.parametric) params layout)
        | .variant layout nConstants blocks =>
          let fieldType := parametric ``GenericOverFunctorParameters.ValType
          let blockType := mkApp (mkConst ``List [.zero]) fieldType
          mkApp4 (parametric ``GenericOverFunctorParameters.TypeManifest.variant)
            params (toExpr layout) (toExpr nConstants)
            (Lean.Expr.mkList blockType (blocks.map (Lean.Expr.mkList fieldType)))
        | .manifest definition =>
          mkApp2 (parametric ``GenericOverFunctorParameters.TypeManifest.manifest) params definition
      mkApp2 (parametric ``GenericOverFunctorParameters.TypeDecl.mk) params manifest

  section LawDecl
    variable (LawClause ValType : Type)
    structure LawDecl : Type where
      flag : LawFlag
      typeParameterLayouts : List TypeParameterLayout
      params : List ValType
      assumptions : List LawClause
      conclusion : LawClause
    deriving FromJson
  end LawDecl

  def LawDecl.toTerm : LawDecl Lean.Expr Lean.Expr → Lean.Expr
    | { flag, typeParameterLayouts, params, assumptions, conclusion } =>
      mkApp5 (parametric ``GenericOverFunctorParameters.LawDecl.mk)
        (toExpr flag)
        (toExpr typeParameterLayouts)
        (Lean.Expr.mkList (parametric ``GenericOverFunctorParameters.ValType) params)
        (Lean.Expr.mkList
          (mkApp (mkConst ``Model.LawClause [.zero])
            (parametric ``GenericOverFunctorParameters.ValType))
          assumptions)
        conclusion

  section LawClause
    variable (Expr ValType : Type)
    inductive LawClause : Type where
      | evaluatesToTrue (condition : Expr)
      | comparesEqual (typeOfLhsAndRhs : ValType) (lhs rhs : Expr)
    deriving FromJson
  end LawClause

  def LawClause.toTerm : LawClause Lean.Expr Lean.Expr → Lean.Expr
    | .evaluatesToTrue condition =>
      mkApp2 (mkConst ``Model.LawClause.evaluatesToTrue [.zero])
        (parametric ``GenericOverFunctorParameters.ValType) condition
    | .comparesEqual typeOfLhsAndRhs lhs rhs =>
      mkApp4 (mkConst ``Model.LawClause.comparesEqual [.zero])
        (parametric ``GenericOverFunctorParameters.ValType) typeOfLhsAndRhs lhs rhs

  section ValType
    variable (ModuleType : Type)
    inductive ValType : Type where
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
    deriving FromJson
  end ValType

  def ValType.toTerm? (dependencyNames : List String)
      : ValType Lean.Expr → Except String Lean.Expr
    | .arrow domain codomain => do
      let domain ← domain.toTerm? dependencyNames
      let codomain ← codomain.toTerm? dependencyNames
      pure (mkApp2 (parametric ``GenericOverFunctorParameters.ValType.arrow) domain codomain)
    | .constr constructor args => do
      let constructor ← constructor.toTerm? dependencyNames
      let args ← args.mapM (·.toTerm? dependencyNames)
      mkApp2 (parametric ``GenericOverFunctorParameters.ValType.constr) constructor
        (Lean.Expr.mkList (parametric ``GenericOverFunctorParameters.ValType) args)
      |> pure
    | .firstClassModule signature =>
      pure (mkApp (parametric ``GenericOverFunctorParameters.ValType.firstClassModule) signature)
    | .object methodNames methodTypes rest => do
      let methodTypes ← methodTypes.mapM (·.toTerm? dependencyNames)
      let rest ←
        match rest with
        | .none => pure .none
        | .some rest => .some <$> rest.toTerm? dependencyNames
      mkApp3 (parametric ``GenericOverFunctorParameters.ValType.object)
        (toExpr methodNames)
        (Lean.Expr.mkList (parametric ``GenericOverFunctorParameters.ValType) methodTypes)
        (Lean.Expr.mkOption (parametric ``GenericOverFunctorParameters.ValType) rest)
      |> pure
    | .quote body => do
      let body ← body.toTerm? dependencyNames
      pure (mkApp (parametric ``GenericOverFunctorParameters.ValType.quote) body)
    | .poly layout body => do
      let body ← body.toTerm? dependencyNames
      pure (mkApp2 (parametric ``GenericOverFunctorParameters.ValType.poly) (toExpr layout) body)
    | .product components => do
      let components ← components.mapM (·.toTerm? dependencyNames)
      mkApp (parametric ``GenericOverFunctorParameters.ValType.product)
        (Lean.Expr.mkList (parametric ``GenericOverFunctorParameters.ValType) components)
      |> pure
    | .var deBruijn =>
      pure (mkApp (parametric ``GenericOverFunctorParameters.ValType.var) (toExpr deBruijn))

  mutual
    partial def ModuleType.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String Lean.Expr := do
      ModuleType.parse? dependencyNames json |>.map (·.toTerm)

    partial def ModuleType.parse?
        (dependencyNames : List String)
        (json : Json)
        : Except String
            (ModuleType Lean.Expr (Named Lean.Expr) (Named Lean.Expr)) := do
      @instFromJsonModuleType
        Lean.Expr
        (Named Lean.Expr)
        (Named Lean.Expr)
        ⟨FunctorParameter.fromJson? dependencyNames⟩
        ⟨ModuleItemAbsentAtRuntime.fromJson? dependencyNames⟩
        ⟨ModuleItemPresentAtRuntime.fromJson? dependencyNames⟩
      |>.fromJson? json

    partial def FunctorParameter.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonFunctorParameter
        Lean.Expr
        ⟨ModuleType.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def ModuleItemAbsentAtRuntime.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String (Named Lean.Expr) := do
      let item (json : Json) : Except String Lean.Expr :=
        @instFromJsonModuleItemAbsentAtRuntime
          Lean.Expr
          Lean.Expr
          ⟨LawDecl.fromJson? dependencyNames⟩
          ⟨TypeDecl.fromJson? dependencyNames⟩
        |>.fromJson? json
        |>.map (·.toTerm)
      @instFromJsonNamed Lean.Expr ⟨item⟩ |>.fromJson? json

    partial def ModuleItemPresentAtRuntime.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String (Named Lean.Expr) := do
      let item (json : Json) : Except String Lean.Expr :=
        @instFromJsonModuleItemPresentAtRuntime
          Lean.Expr
          Lean.Expr
          ⟨ModuleType.fromJson? dependencyNames⟩
          ⟨ValType.fromJson? dependencyNames⟩
        |>.fromJson? json
        |>.map (·.toTerm)
      @instFromJsonNamed Lean.Expr ⟨item⟩ |>.fromJson? json

    partial def TypeDecl.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonTypeDecl
        Lean.Expr
        ⟨ValType.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def LawDecl.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonLawDecl
        Lean.Expr
        Lean.Expr
        ⟨LawClause.fromJson? dependencyNames⟩
        ⟨ValType.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def LawClause.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonLawClause
        Lean.Expr
        Lean.Expr
        ⟨Expr.fromJson? dependencyNames⟩
        ⟨ValType.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def ValType.fromJson?
        (dependencyNames : List String)
        (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonValType
        Lean.Expr
        ⟨ModuleType.fromJson? dependencyNames⟩
      |>.fromJson? json
      >>= (·.toTerm? dependencyNames)

    partial def Expr.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonExpr
        Lean.Expr
        (Binder Lean.Expr)
        (Bound Lean.Expr Lean.Expr)
        Lean.Expr
        Lean.Expr
        Lean.Expr
        Lean.Expr
        ⟨BlockSwitchCase.fromJson? dependencyNames⟩
        ⟨Binder.fromJson? dependencyNames⟩
        ⟨Bound.fromJson? dependencyNames⟩
        ⟨ImmediateSwitchCase.fromJson? dependencyNames⟩
        ⟨ScalarOperation.fromJson? dependencyNames⟩
        ⟨StringSwitchCase.fromJson? dependencyNames⟩
        ⟨Value.fromJson? dependencyNames⟩
      |>.fromJson? json
      >>= (·.toTerm? dependencyNames)

    partial def Binder.fromJson? (dependencyNames : List String) (json : Json)
        : Except String (Binder Lean.Expr) := do
      @instFromJsonBinder
        Lean.Expr
        ⟨ValType.fromJson? dependencyNames⟩
      |>.fromJson? json

    partial def Bound.fromJson? (dependencyNames : List String) (json : Json)
        : Except String (Bound Lean.Expr Lean.Expr) := do
      @instFromJsonBound
        Lean.Expr
        Lean.Expr
        ⟨Expr.fromJson? dependencyNames⟩
        ⟨ValType.fromJson? dependencyNames⟩
      |>.fromJson? json

    partial def Value.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonValue
        Lean.Expr
        ⟨Indirection.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def Indirection.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonIndirection
        Lean.Expr
        ⟨Block.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def Block.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonBlock
        Lean.Expr
        Lean.Expr
        ⟨Expr.fromJson? dependencyNames⟩
        ⟨Value.fromJson? dependencyNames⟩
      |>.fromJson? json
      >>= Block.toTerm?

    partial def ScalarOperation.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonScalarOperation
        Lean.Expr
        ⟨Expr.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def ImmediateSwitchCase.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonImmediateSwitchCase
        Lean.Expr
        ⟨Expr.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def BlockSwitchCase.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonBlockSwitchCase
        Lean.Expr
        ⟨Expr.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)

    partial def StringSwitchCase.fromJson? (dependencyNames : List String) (json : Json)
        : Except String Lean.Expr := do
      @instFromJsonStringSwitchCase
        Lean.Expr
        ⟨Expr.fromJson? dependencyNames⟩
      |>.fromJson? json
      |>.map (·.toTerm)
  end
end WorkaroundForPr14959

def readJson (path : System.FilePath) : IO Json := do
  let fileContents : String ← IO.FS.readFile path
  Json.parse fileContents |> IO.ofExcept

def addTopLevelDefinition (name : Name) (type : Lean.Expr) (value : Lean.Expr)
    : CoreM Unit := do
  let depth := max (maxRecDepth.get (← getOptions)) value.sizeWithoutSharing
  withOptions (maxRecDepth.set · depth) <| addAndCompile <| .defnDecl
    { name, levelParams := [], type, value, hints := .abbrev, safety := .safe }
  enableRealizationsForConst name

def generalizeParametric
    (binder : Name → BinderInfo → Lean.Expr → Lean.Expr → Lean.Expr)
    (term : Lean.Expr) : Lean.Expr :=
  let typeConstructor := mkFVar ⟨`AbstractTypeConstructor⟩
  let parametricReplaced :=
    term.replace fun subterm =>
      if subterm.isAppOf ``Model.FunctorParameter.applicative then some subterm
      else if subterm.isConstOf ``Model.Parametric
      then some typeConstructor
      else none
  binder `AbstractTypeConstructor .implicit
    (mkForall `params .default
      (mkApp (mkConst ``List [.zero]) (mkConst ``Model.TypeParameterLayout))
      (mkForall `result .default (mkConst ``Model.TypeParameterLayout)
        (mkSort .one)))
    (parametricReplaced.abstract #[typeConstructor])

def addSignatureItem (namespace_ : Name) (itemType : Name)
    (named : Named Lean.Expr)
    : CommandElabM Lean.Expr := do
  let { kind, name, item } := named
  let constant := namespace_ ++ .mkSimple kind ++ .mkSimple name
  let hasAbstractTypes :=
    (item.findExt? fun term =>
      if term.isAppOf ``Model.FunctorParameter.applicative then .done
      else if term.isConstOf ``Model.Parametric.parametric then .found
      else .visit).isSome
  let generalize binder term :=
    if hasAbstractTypes then term else generalizeParametric binder term
  liftCoreM <|
    addTopLevelDefinition constant
      (generalize mkForall (parametric itemType))
      (generalize mkLambda item)
  elabCommand (← `(attribute [simp, reducible] $(mkIdent constant)))
  if hasAbstractTypes
  then return mkConst constant
  else return mkApp (mkConst constant) (mkConst ``Model.Parametric)

def addSignatureItems (namespace_ : Name) (itemType : Name)
    : List (Named Lean.Expr) →
      CommandElabM (List (Named Lean.Expr)) :=
  List.mapM fun named => do
    return { named with item := ← addSignatureItem namespace_ itemType named }

elab "_do_not_use_this_outside_automatically_generated_files%" : command => do
  let file : System.FilePath := ← getFileName
  let some unit := file.fileStem >>= (·.dropPrefix? "extracted_oxcaml_")
    | throwError "{file} is not named `extracted_oxcaml_<unit>.lean`"
  let unit : String := unit.toString
  let prefixComponents : Name :=
    `Oxbow.Extracted ++ .mkSimple unit.capitalize
  let env : Lean.Environment ← getEnv
  let dependencyNames : List String :=
    env.allImportedModuleNames.toList.filterMap fun imported =>
      imported.toString.dropPrefix? "extracted_oxcaml_"
      |>.map (·.toString.capitalize)
  let interface : Json ← file.withFileName s!"{unit}.intf.json" |> readJson
  let implementation : Json ← file.withFileName s!"{unit}.impl.json" |> readJson
  let interface ←
    WorkaroundForPr14959.ModuleType.parse?
      dependencyNames
      interface
    |> IO.ofExcept
  let interface : Lean.Expr ←
    match interface with
    | .signature absent present => do
      let absent ←
        addSignatureItems (prefixComponents ++ `Interface)
          ``GenericOverFunctorParameters.ModuleItemAbsentAtRuntime absent
      let present ←
        addSignatureItems (prefixComponents ++ `Interface)
          ``GenericOverFunctorParameters.ModuleItemPresentAtRuntime present
      pure (WorkaroundForPr14959.ModuleType.signature absent present).toTerm
    | functor => pure functor.toTerm
  let implementation : Lean.Expr ←
    WorkaroundForPr14959.Expr.fromJson?
      dependencyNames
      implementation
    |> IO.ofExcept
  let dependency : Lean.Expr :=
    mkApp2 (mkConst ``Prod [.zero, .zero])
      (mkConst ``String)
      (parametric ``GenericOverFunctorParameters.ModuleType)
  let dependencies : Lean.Expr :=
    (dependencyNames.map fun name =>
      mkApp4 (mkConst ``Prod.mk [.zero, .zero])
        (mkConst ``String)
        (parametric ``GenericOverFunctorParameters.ModuleType)
        (toExpr name)
        (mkConst (`Oxbow.Extracted ++ .mkSimple name ++ `interface)))
    |> Lean.Expr.mkList dependency
  liftCoreM do
    addTopLevelDefinition (prefixComponents ++ `dependencies)
      (mkApp (mkConst ``List [Level.zero]) dependency)
      dependencies
    addTopLevelDefinition (prefixComponents ++ `interface)
      (parametric ``GenericOverFunctorParameters.ModuleType) interface
    addTopLevelDefinition (prefixComponents ++ `implementation)
      (mkConst ``Model.Expr) implementation
  let simpDeps ←
    `(attribute [simp] $(mkIdent (prefixComponents ++ `dependencies)))
  let simpIntf ←
    `(attribute [simp] $(mkIdent (prefixComponents ++ `interface)))
  let simpImpl ←
    `(attribute [simp] $(mkIdent (prefixComponents ++ `implementation)))
  elabCommand simpDeps
  elabCommand simpIntf
  elabCommand simpImpl

end Oxbow.BuildSystem
