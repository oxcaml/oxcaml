namespace Oxbow.Model

inductive PredefinedType : Type where
  | bool
  | int
  | option

inductive ModuleStatics : Type where
  /--
  An imported dependency.
  Note that only its signature is accessible;
  its implementation is invisible for modularity.
  -/
  | compilationUnit (fullyQualifiedName : String)
  | var (deBruijn : Nat)
  | field (within : ModuleStatics) (index : Nat)

mutual
  universe u
  variable (AbstractTypeConstructor : (arity : Nat) → Type u)

  structure ModuleType : Type u where
    absent : List TypeDecl
    present : List ModuleItemPresentAtRuntime

  inductive ModuleItemPresentAtRuntime : Type u where
    | mod (moduleType : ModuleType)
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
    | var (deBruijn : Nat)

  inductive TypeConstr : Type u where
    | field (within : ModuleStatics) (index : Nat)
    | predef (predef : PredefinedType)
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
    | { absent, present } =>
      { absent := absent.map (·.parameterize)
      , present := present.map (·.parameterize)
      }

  @[simp]
  def ModuleItemPresentAtRuntime.parameterize
      : ModuleItemPresentAtRuntime AbstractTypeConstructor ->
      ModuleItemPresentAtRuntime Parametric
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
    | .var deBruijn => .var deBruijn

  @[simp]
  def TypeConstr.parameterize
      : TypeConstr AbstractTypeConstructor -> TypeConstr Parametric
    | .field within index => .field within index
    | .predef predef => .predef predef
end

inductive IntegralWidth : Type where
  | int
  | int32
  | int64
  | nativeint

inductive IntegralBinaryScalarOperation : Type where
  | modulo

inductive BinaryScalarOperation : Type where
  | integral (integral : IntegralBinaryScalarOperation)

structure Immediate : Type where
  bitsAboveLsb : BitVec 63

inductive BlockKind : Type where
  | values
  | bytes
  | closure
  | notYetSupported

@[simp]
def BlockKind.ofTag (tag : UInt8) : BlockKind :=
  if tag < 244 then .values else
  if tag > 250 then .bytes else
  if tag = 247 then .closure else
  .notYetSupported

inductive Primitive : Type where
  | physicalEquality

inductive Mutability : Type where
  | immutable
  | mutable

mutual
  inductive Expr : Type where
    | apply (func : Expr) (arg : Expr)
    | block (tag : UInt8) (mutability : Mutability) (fields : List Expr)
    | compilationUnit (fullyQualifiedName : String)
    | field (indexInto : Expr) (index : Nat)
    | function (body : Expr)
    | letBinding (bound : Expr) (body : Expr)
    | primitive (primitive : Primitive) (args : List Expr)
    | scalarOperation (operation : ScalarOperation)
    | switch
        (scrutinee : Expr)
        (nImmediates : Nat)
        (nBlocks : Nat)
        (immediates : List ImmediateSwitchCase)
        (blocks : List BlockSwitchCase)
        (failAction : Option Expr)
    | val (value : Value)
    | var (deBruijn : Nat)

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

  inductive ScalarOperation : Type where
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
  | .block tag mutability fields =>
    .block tag mutability (fields.map (·.substitute replacement deBruijn))
  | .compilationUnit fullyQualifiedName => .compilationUnit fullyQualifiedName
  | .field indexInto index =>
    .field (indexInto.substitute replacement deBruijn) index
  | .function body => .function (body.substitute replacement deBruijn.succ)
  | .letBinding bound body =>
    .letBinding
      (bound.substitute replacement deBruijn)
      (body.substitute replacement deBruijn.succ)
  | .primitive operation args =>
    .primitive operation (args.map (·.substitute replacement deBruijn))
  | .scalarOperation (.binary width operation lhs rhs) =>
    .scalarOperation
      (.binary width operation
        (lhs.substitute replacement deBruijn)
        (rhs.substitute replacement deBruijn))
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
  | .val value => .val value
  | .var index =>
    if index < deBruijn then .var index else
    if index = deBruijn then .val replacement else
    .var (index - 1)
termination_by expr => expr
decreasing_by
  all_goals first
    | decreasing_tactic
    | (rename_i member
       have := List.sizeOf_lt_of_mem member
       simp_all
       omega)

@[simp]
def Expr.substituteCompilationUnits!
    (dependencies : List (String × Value))
    : Expr → Expr
  | .apply func arg =>
    .apply
      (func.substituteCompilationUnits! dependencies)
      (arg.substituteCompilationUnits! dependencies)
  | .block tag mutability fields =>
    .block tag mutability
      (fields.map (Expr.substituteCompilationUnits! dependencies))
  | .compilationUnit fullyQualifiedName =>
    match List.lookup fullyQualifiedName dependencies with
    | .some dependency => .val dependency
    | .none =>
      panic! s!"no dependency compilation unit named \"{fullyQualifiedName}\""
  | .field indexInto index =>
    .field (indexInto.substituteCompilationUnits! dependencies) index
  | .function body =>
    .function (body.substituteCompilationUnits! dependencies)
  | .letBinding bound body =>
    .letBinding
      (bound.substituteCompilationUnits! dependencies)
      (body.substituteCompilationUnits! dependencies)
  | .primitive operation args =>
    .primitive operation
      (args.map (Expr.substituteCompilationUnits! dependencies))
  | .scalarOperation (.binary width operation lhs rhs) =>
    .scalarOperation
      (.binary width operation
        (lhs.substituteCompilationUnits! dependencies)
        (rhs.substituteCompilationUnits! dependencies))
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
  | .val value => .val value
  | .var index => .var index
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
  ValType.arrow ValType.constr ValType.firstClassModule ValType.poly ValType.var
  -- Expr
  Expr.apply Expr.block Expr.compilationUnit Expr.field Expr.function
  Expr.letBinding Expr.primitive Expr.scalarOperation Expr.switch
  Expr.val Expr.var
  -- Please keep this up to date when adding new constructors!

end Oxbow.Model
