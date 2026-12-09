import Oxbow.Reduction
open Oxbow.Model
open Oxbow.Reduction

universe u a b c l r

namespace Oxbow.SemanticTypes

structure PER (α : Type u) where
  eq : α → α → Prop
  symmetric {a b} : eq a b → eq b a
  transitive {a b c} : eq a b → eq b c → eq a c

@[simp]
def PER.RespectsLayout (per : PER Value) (layout : Layout) : Prop :=
  ∀ {v₁ v₂ : Value}, (inDomain : per.eq v₁ v₂) → layout.CanRepresent v₁

inductive _root_.Oxbow.Model.Value.IsListOfLength : Nat → Value → Prop where
  | nil : IsListOfLength 0 (.immediate ⟨0⟩)
  | cons {head tail : Value} {length : Nat}
      (isList : IsListOfLength length tail)
      : IsListOfLength length.succ
          (.block
            (.noMutableFields { tag := 0, contents := .values [head, tail] }))

namespace PER
  def always {α : Type u} : PER α where
    eq _ _ := True
    symmetric _ := True.intro
    transitive _ _ := True.intro

  def never {α : Type u} : PER α where
    eq _ _ := False
    symmetric := nofun
    transitive := nofun

  instance inhabited {α}: Inhabited (PER α) where
    default := always

  def diagonal {α : Type u} : PER α where
    eq := Eq
    symmetric := Eq.symm
    transitive := Eq.trans

  inductive OfUnaryPredicate {α : Type u} (predicate : α → Prop)
      : α → α → Prop where
    | validAndEqual {a : α} (valid : predicate a)
        : OfUnaryPredicate predicate a a

  def ofUnaryPredicate {α : Type u} (predicate : α → Prop) : PER α where
    eq := OfUnaryPredicate predicate
    symmetric
      | .validAndEqual valid => .validAndEqual valid
    transitive
      | .validAndEqual valid, .validAndEqual _ => .validAndEqual valid

  def alwaysOrNever {α : Type u} (condition : Prop) : PER α where
    eq _ _ := condition
    symmetric h := h
    transitive h _ := h

  def refine {α : Type u} (condition : α → Prop) (per : PER α) : PER α where
    eq lhs rhs := per.eq lhs rhs ∧ condition lhs ∧ condition rhs
    symmetric
      | ⟨e, pl, pr⟩ => ⟨per.symmetric e, pr, pl⟩
    transitive
      | ⟨ab, pa, _⟩, ⟨bc, _, pc⟩ => ⟨per.transitive ab bc, pa, pc⟩

  def law
      (predicateOnValuesInBlock : List Value → Prop)
      (relationForTheUnrefinedBlock : PER Value)
      : PER Value :=
    PER.refine
      (Value.predicateOnValuesInBlock predicateOnValuesInBlock)
      relationForTheUnrefinedBlock

  def forAll {α : Type a} {β : Type b} (parameterized : α → PER β) : PER β where
    eq lhs rhs := ∀ a : α, parameterized a |>.eq lhs rhs
    symmetric h a := parameterized a |>.symmetric (h a)
    transitive xy yz a := parameterized a |>.transitive (xy a) (yz a)

  def forAllWhere {α : Type a} {β : Type b}
      (precondition : α → Prop)
      (parameterized : (a : α) → (preconditionHolds : precondition a) → PER β)
      : PER β where
    eq lhs rhs :=
      (a : α) →
      (preconditionHolds : precondition a) →
      (parameterized a preconditionHolds).eq lhs rhs
    symmetric h a pre := parameterized a pre |>.symmetric (h a pre)
    transitive xy yz a pre :=
      parameterized a pre |>.transitive (xy a pre) (yz a pre)

  abbrev RelatesExpressionsAfterReduction
      (Step : Expr → Expr → Prop) (relation : PER Value) (lhs rhs : Expr)
      : Prop :=
    ∃ lhsValue rhsValue,
      Reduce Step lhs lhsValue ∧
      Reduce Step rhs rhsValue ∧
      relation.eq lhsValue rhsValue

  inductive Extensionality {Step}
      (layout : Layout) (domain codomain : PER Value)
      : Expr → Expr → Prop where
    | extensionality
        (domainRespectsLayout : domain.RespectsLayout layout)
        {body₁ body₂ : Expr}
        (totalAndAlwaysRelated
          : {a₁ a₂ : Value} →
            (inDomain : domain.eq a₁ a₂) →
            let a₁Representable : layout.CanRepresent a₁ :=
              inDomain |> domainRespectsLayout
            let a₂Representable : layout.CanRepresent a₂ :=
              inDomain |> domain.symmetric |> domainRespectsLayout
            codomain.RelatesExpressionsAfterReduction Step
              (body₁.substitute a₁ a₁Representable)
              (body₂.substitute a₂ a₂Representable))
        : Extensionality layout domain codomain body₁ body₂

  @[pp_nodot]
  def extensionality {Step : Expr → Expr → Prop} [S : StepRelation Step]
      (layout : Layout) (domain codomain : PER Value)
      : PER Expr where
    eq := @Extensionality Step layout domain codomain
    symmetric {body}
      | .extensionality domainRespectsLayout totalAndAlwaysRelated => by
        constructor
        intro a₁ a₂ domainEq
        obtain ⟨b₂, b₁, r₂, r₁, related⟩ :=
          domainEq |> domain.symmetric |> totalAndAlwaysRelated
        exact ⟨b₁, b₂, r₁, r₂, codomain.symmetric related⟩
    transitive {body₁ body₂ body₃}
      | .extensionality d₁₂ r₁₂, .extensionality d₂₃ r₂₃ => by
        constructor
        intro a₁ a₃ domainEq
        obtain ⟨b₁, b₂, r₁, r₂, related₁₂⟩ :=
          domainEq |> r₁₂
        obtain ⟨b₂', b₃, r₂', r₃, related₂₃⟩ :=
          domainEq |> domain.transitive (domain.symmetric domainEq) |> r₂₃
        cases S.deterministic r₂ r₂'
        exact ⟨b₁, b₃, r₁, r₃, codomain.transitive related₁₂ related₂₃⟩

  inductive Closure {Step} [S : StepRelation Step]
      (domain : PER Value)
      (codomain : PER Value)
      : Value → Value → Prop where
    | closure {layout : Layout} {f g : Expr}
        (extensional : @extensionality Step S layout domain codomain |>.eq f g)
        : Closure domain codomain
            (.block
              (.noMutableFields { tag := 247, contents := .closure layout f }))
            (.block
              (.noMutableFields { tag := 247, contents := .closure layout g }))

  @[pp_nodot]
  def closure {Step} [S : StepRelation Step]
      (domain : PER Value)
      (codomain : PER Value)
      : PER Value where
    eq := @Closure Step S domain codomain
    symmetric
      | .closure extensional =>
        .closure ((extensionality _ domain codomain).symmetric extensional)
    transitive
      | .closure ab, .closure bc =>
        .closure ((extensionality _ domain codomain).transitive ab bc)

  inductive EmptyList {α} : List α → List α → Prop where
    | emptyList : EmptyList [] []

  @[pp_nodot]
  def emptyList {α : Type u} : PER (List α) where
    eq := EmptyList
    symmetric
      | .emptyList => .emptyList
    transitive
      | .emptyList, .emptyList => .emptyList

  inductive Immediate : Value → Value → Prop where
    | imm {bitsAboveLsb : BitVec 63}
        : Immediate (.immediate { bitsAboveLsb }) (.immediate { bitsAboveLsb })

  @[pp_nodot]
  def immediate : PER Value where
    eq := Immediate
    symmetric
      | .imm => .imm
    transitive
      | .imm, .imm => .imm

  inductive RefinedImmediate (condition : BitVec 63 → Prop)
      : Value → Value → Prop where
    | refinedImm {bitsAboveLsb : BitVec 63} (refined : condition bitsAboveLsb)
        : RefinedImmediate condition
            (.immediate { bitsAboveLsb })
            (.immediate { bitsAboveLsb })

  @[pp_nodot]
  def refinedImmediate (condition : BitVec 63 → Prop) : PER Value where
    eq := RefinedImmediate condition
    symmetric
      | .refinedImm r => .refinedImm r
    transitive
      | .refinedImm r, .refinedImm _ => .refinedImm r

  inductive Boolean : Value → Value → Prop where
    | false
        : Boolean
            (.immediate { bitsAboveLsb := 0 })
            (.immediate { bitsAboveLsb := 0 })
    | true
        : Boolean
            (.immediate { bitsAboveLsb := 1 })
            (.immediate { bitsAboveLsb := 1 })

  @[pp_nodot]
  def boolean : PER Value where
    eq := Boolean
    symmetric
      | .false => .false
      | .true => .true
    transitive
      | .false, .false => .false
      | .true, .true => .true

  inductive OxCamlOption (ifSome : PER Value) : Value → Value → Prop where
    | none
        : OxCamlOption ifSome
            (.immediate { bitsAboveLsb := 0 })
            (.immediate { bitsAboveLsb := 0 })
    | some
        {lhs rhs : Value}
        (relatedValuesInSome : ifSome.eq lhs rhs)
        : OxCamlOption ifSome
            (.block
              (.noMutableFields { tag := 0, contents := .values [lhs] }))
            (.block
              (.noMutableFields { tag := 0, contents := .values [rhs] }))

  @[pp_nodot]
  def option (ifSome : PER Value) : PER Value where
    eq := OxCamlOption ifSome
    symmetric
      | .none => .none
      | .some s => .some (ifSome.symmetric s)
    transitive
      | .none, .none => .none
      | .some ab, .some bc => .some (ifSome.transitive ab bc)

  inductive OxCamlList (element : PER Value) : Value → Value → Prop where
    | nil
        : OxCamlList element
            (.immediate { bitsAboveLsb := 0 })
            (.immediate { bitsAboveLsb := 0 })
    | cons
        {lhsHead rhsHead : Value}
        (headsRelated : element.eq lhsHead rhsHead)
        {lhsTail rhsTail : Value}
        (tailsRelated : OxCamlList element lhsTail rhsTail)
        : OxCamlList element
            (.block
              (.noMutableFields
                { tag := 0, contents := .values [lhsHead, lhsTail] }))
            (.block
              (.noMutableFields
                { tag := 0, contents := .values [rhsHead, rhsTail] }))

  @[pp_nodot]
  def list (element : PER Value) : PER Value where
    eq := OxCamlList element
    symmetric related := by
      induction related with
      | nil => exact .nil
      | cons heads _ tails => exact .cons (element.symmetric heads) tails
    transitive {_ _ c} ab bc := by
      induction ab generalizing c with
      | nil => cases bc; exact .nil
      | cons heads₁₂ _ tails₁₂ =>
        cases bc with
        | cons heads₂₃ tails₂₃ =>
          exact .cons (element.transitive heads₁₂ heads₂₃) (tails₁₂ tails₂₃)

  inductive ModuleRuntimeBlock (relationOnValuesInTheBlock : PER (List Value))
      : Value → Value → Prop where
    | moduleRuntimeBlock
        {lhs rhs}
        (valuesSatisfyRelation : relationOnValuesInTheBlock.eq lhs rhs)
        : ModuleRuntimeBlock relationOnValuesInTheBlock
            (.block (.noMutableFields { tag := 0, contents := .values lhs }))
            (.block (.noMutableFields { tag := 0, contents := .values rhs }))

  @[pp_nodot]
  def moduleRuntimeBlock
      (relationOnValuesInTheBlock : PER (List Value))
      : PER Value where
    eq := ModuleRuntimeBlock relationOnValuesInTheBlock
    symmetric
      | .moduleRuntimeBlock valuesSatisfyRelation =>
        .moduleRuntimeBlock
          (relationOnValuesInTheBlock.symmetric valuesSatisfyRelation)
    transitive
      | .moduleRuntimeBlock ab, .moduleRuntimeBlock bc =>
        .moduleRuntimeBlock (relationOnValuesInTheBlock.transitive ab bc)

  inductive Cons {α} (headRelation : PER α) (tailRelation : PER (List α))
      : List α → List α → Prop where
    | cons
        {lhsHead rhsHead}
        (headSatisfiesRelation : headRelation.eq lhsHead rhsHead)
        {lhsTail rhsTail}
        (tailSatisfiesRelation : tailRelation.eq lhsTail rhsTail)
        : Cons
            headRelation
            tailRelation
            (lhsHead :: lhsTail)
            (rhsHead :: rhsTail)

  @[pp_nodot]
  def cons {α} (headRelation : PER α) (tailRelation : PER (List α))
      : PER (List α) where
    eq := Cons headRelation tailRelation
    symmetric
      | .cons headSatisfiesRelation tailSatisfiesRelation =>
        .cons
          (headRelation.symmetric headSatisfiesRelation)
          (tailRelation.symmetric tailSatisfiesRelation)
    transitive
      | .cons abHead abTail, .cons bcHead bcTail =>
        .cons
          (headRelation.transitive abHead bcHead)
          (tailRelation.transitive abTail bcTail)

  inductive Variant (nConstants : Nat) (fields : UInt8 → PER (List Value))
      : Value → Value → Prop where
    | immediate {imm : Model.Immediate}
        (constantInRange : imm.bitsAboveLsb.toNat < nConstants)
        : Variant nConstants fields (.immediate imm) (.immediate imm)
    | block {tag} (tagDenotesValues : BlockKind.ofTag tag = .values)
        {lhs rhs : List Value} (fieldsMatch : fields tag |>.eq lhs rhs)
        : Variant nConstants fields
            (.block
              (.noMutableFields
                { tag, contents := tagDenotesValues ▸ .values lhs }))
            (.block
              (.noMutableFields
                { tag, contents := tagDenotesValues ▸ .values rhs }))

  @[pp_nodot]
  def variant (nConstants : Nat) (fields : UInt8 → PER (List Value)) : PER Value where
    eq := Variant nConstants fields
    symmetric
      | .immediate valid => .immediate valid
      | .block tagDenotesValues related =>
        .block tagDenotesValues ((fields _).symmetric related)
    transitive ab bc := by
      cases ab with
      | immediate inRange => cases bc; exact .immediate inRange
      | @block tag tagDenotesValues lhs middle lhsMiddle =>
        generalize middleEq :
          Value.block (.noMutableFields ⟨tag, tagDenotesValues ▸ .values middle⟩) = value at bc
        cases bc with
        | immediate => cases middleEq
        | @block _ _ middle' _ middleRhs =>
          obtain ⟨rfl, contentsEq⟩ :=
            Block.mk.inj (Indirection.noMutableFields.inj (Value.block.inj middleEq))
          have fieldsEq : BlockContents.values middle = .values middle' :=
            eq_of_heq ((eqRec_heq _ _).symm.trans (contentsEq.trans (eqRec_heq _ _)))
          cases fieldsEq
          exact .block tagDenotesValues ((fields _).transitive lhsMiddle middleRhs)

  theorem closure.applies {Step} [S : StepRelation Step]
      {domain codomain : PER Value} {f argument}
      (fRelated : (@closure Step S domain codomain).eq f f)
      (argumentRelated : domain.eq argument argument)
      : ∃ result, Reduce Step (.apply (.val f) (.val argument)) result := by
    cases fRelated with
    | closure extensional =>
      cases extensional with
      | extensionality domainRespectsLayout totalAndAlwaysRelated =>
        obtain ⟨result, -, reduces, -, -⟩ :=
          totalAndAlwaysRelated argumentRelated
        exists result
        exact
          .step
            (S.applyValues (domainRespectsLayout argumentRelated))
            reduces

  theorem OxCamlList.isList {element lhs rhs}
      (related : OxCamlList element lhs rhs)
      : ∃ length, lhs.IsListOfLength length := by
    induction related with
    | nil => exact ⟨0, .nil⟩
    | cons _ _ tail =>
      obtain ⟨length, isList⟩ := tail
      exact ⟨length + 1, .cons isList⟩
end PER

namespace Statics
  structure AbstractType : Type 0 where
    abstractTypeRelation : PER Value

  structure DefinedElsewhere : Type 0 where
    -- empty

  structure Nil : Type 0 where
    -- empty

  structure Cons (Head Tail : Type 0) : Type 0 where
    head : Head
    tail : Tail

  structure AbstractModuleType : Type 0 where
    -- empty

  structure ModuleType (Absent Present : Type 0) : Type 0 where
    absent : Absent
    present : Present

  structure ModuleTypeDecl (Decl : Type 0) : Type 0 where
    moduleTypeDecl : Decl

  structure ModuleDecl (Decl : Type 0) : Type 0 where
    moduleDecl : Decl

  structure ValDecl (Decl : Type 0) : Type 0 where
    valDecl : Decl

  structure TypeDeclaration (Decl : Type 0) : Type 0 where
    typeDeclaration : Decl

  structure Arrow (Domain Codomain : Type 0) : Type 0 where
    domain : Domain
    codomain : Codomain

  structure TypeConstr (Constr Args : Type 0) : Type 0 where
    constr : Constr
    args : Args

  structure FirstClassModule (Signature : Type 0) : Type 0 where
    signature : Signature

  structure Poly (Body : Type 0) : Type 0 where
    body : Body
end Statics

end Oxbow.SemanticTypes

open Oxbow.SemanticTypes

abbrev _root_.Oxbow.Model.TypeParameterLayout.immediate : TypeParameterLayout :=
  .fixedLayout (.value { nonNull := .immediate, nullability := .nonNull })

abbrev _root_.Oxbow.Model.TypeParameterLayout.generalValue : TypeParameterLayout :=
  .fixedLayout (.value { nonNull := .generalValue, nullability := .nonNull })

@[simp]
def Oxbow.SemanticTypes.PER.RespectsParameterLayout (relation : PER Value)
    : TypeParameterLayout → Prop
  | .fixedLayout layout => relation.RespectsLayout layout
  | .layoutPolymorphic => True

abbrev Oxbow.SemanticTypes.PER.InLayout (layout : TypeParameterLayout) : Type 0 :=
  { relation : PER Value // relation.RespectsParameterLayout layout }

structure Oxbow.SemanticTypes.PER.WithLayout : Type 0 where
  layout : TypeParameterLayout
  relation : PER Value
  respectsLayout : relation.RespectsParameterLayout layout

theorem Oxbow.SemanticTypes.PER.RespectsParameterLayout.ofImplies
    {relation relation' : PER Value} {layout : TypeParameterLayout}
    (implies : ∀ {v₁ v₂}, relation.eq v₁ v₂ → relation'.eq v₁ v₂)
    (respects : relation'.RespectsParameterLayout layout)
    : relation.RespectsParameterLayout layout := by
  cases layout with
  | fixedLayout _ => exact fun related => respects (implies related)
  | layoutPolymorphic => trivial

theorem Oxbow.SemanticTypes.PER.RespectsParameterLayout.lift
    {relation : PER Value} {sub super : TypeParameterLayout}
    (subsumes : sub.subsumes super = true)
    (respects : relation.RespectsParameterLayout sub)
    : relation.RespectsParameterLayout super := by
  cases super with
  | layoutPolymorphic => trivial
  | fixedLayout super =>
    cases sub with
    | layoutPolymorphic => simp at subsumes
    | fixedLayout sub =>
      exact fun related => Layout.subsumes.canRepresent subsumes (respects related)

def Oxbow.SemanticTypes.PER.InLayout.never {layout : TypeParameterLayout}
    : PER.InLayout layout :=
  ⟨PER.never, .ofImplies (relation' := PER.never) id (by
    cases layout with
    | fixedLayout _ => exact fun related => False.elim related
    | layoutPolymorphic => trivial)⟩

instance {layout} : Inhabited (PER.InLayout layout) where
  default := .never

instance : Inhabited PER.WithLayout where
  default := ⟨.layoutPolymorphic, PER.InLayout.never.val, PER.InLayout.never.property⟩

theorem Oxbow.SemanticTypes.PER.immediate.respectsLayout
    : PER.immediate.RespectsParameterLayout .immediate := by
  rintro _ _ ⟨⟩; exact .value (.nonNull .immediate)

theorem Oxbow.SemanticTypes.PER.boolean.respectsLayout
    : PER.boolean.RespectsParameterLayout .immediate := by
  rintro _ _ (⟨⟩ | ⟨⟩) <;> exact .value (.nonNull .immediate)

theorem Oxbow.SemanticTypes.PER.option.respectsLayout {ifSome : PER Value}
    : (PER.option ifSome).RespectsParameterLayout .generalValue := by
  rintro _ _ (⟨⟩ | ⟨_⟩)
  · exact .value (.nonNull .generalValueImmediate)
  · exact .value (.nonNull .generalValueBlock)

theorem Oxbow.SemanticTypes.PER.list.respectsLayout {element : PER Value}
    : (PER.list element).RespectsParameterLayout .generalValue := by
  rintro _ _ (⟨⟩ | ⟨_, _⟩)
  · exact .value (.nonNull .generalValueImmediate)
  · exact .value (.nonNull .generalValueBlock)

theorem Oxbow.SemanticTypes.PER.closure.respectsLayout
    {Step} [S : StepRelation Step] {domain codomain : PER Value}
    : (@PER.closure Step S domain codomain).RespectsParameterLayout .generalValue := by
  rintro _ _ ⟨_⟩; exact .value (.nonNull .generalValueBlock)

@[simp, reducible]
def SemanticTypeConstructor
    : (params : List TypeParameterLayout) → (result : TypeParameterLayout) →
      Type 0
  | [], result => PER.InLayout result
  | param :: params, result =>
    PER.InLayout param → SemanticTypeConstructor params result

def SemanticTypeConstructor.curry {result : TypeParameterLayout}
    (params : List TypeParameterLayout) (body : List PER.WithLayout → PER.InLayout result) :
    SemanticTypeConstructor params result :=
  match params with
  | [] => body []
  | param :: tail => fun arg => curry tail (fun args => body (⟨param, arg.val, arg.property⟩ :: args))

def Oxbow.SemanticTypes.PER.variantInLayout (layout : TypeParameterLayout) (nConstants : Nat)
    (blocks : List (List (PER Value))) : PER.InLayout layout :=
  let fields (tag : UInt8) :=
    match blocks[tag.toNat]? with
    | none => PER.never
    | some relations => relations.foldr PER.cons PER.emptyList
  let relation := PER.variant nConstants fields
  match layout with
  | .fixedLayout layout =>
    ⟨PER.refine layout.CanRepresent relation, fun ⟨_, lhsRepresentable, _⟩ => lhsRepresentable⟩
  | .layoutPolymorphic => ⟨relation, trivial⟩

structure AnySemanticTypeConstructor : Type 0 where
  params : List TypeParameterLayout
  result : TypeParameterLayout
  constructor : SemanticTypeConstructor params result

instance : Inhabited AnySemanticTypeConstructor where
  default := ⟨[], .layoutPolymorphic, .never⟩

@[simp]
def _root_.Oxbow.Model.ModuleType.validWrtExtraction
    (userSuppliedRefinedSignature : ModuleType SemanticTypeConstructor)
    (extractedParametricSignature : ModuleType Parametric)
    : Prop :=
  userSuppliedRefinedSignature.parameterize = extractedParametricSignature

@[simp]
def _root_.Oxbow.Model.PredefinedType.structuralRelation!
    : PredefinedType → AnySemanticTypeConstructor
  | .int => ⟨[], .immediate, ⟨PER.immediate, PER.immediate.respectsLayout⟩⟩
  | .bool => ⟨[], .immediate, ⟨PER.boolean, PER.boolean.respectsLayout⟩⟩
  /- CR-soon wsturgeon: `PER.option` needs a layout as well. -/
  | .option =>
    ⟨[.layoutPolymorphic], .generalValue,
      fun ifSome => ⟨PER.option ifSome.val, PER.option.respectsLayout⟩⟩
  | .list =>
    ⟨[.layoutPolymorphic], .generalValue,
      fun element => ⟨PER.list element.val, PER.list.respectsLayout⟩⟩
  | _ => panic! "predefined type not yet implemented"

instance : Inhabited (ModuleType SemanticTypeConstructor) where
  default := .signature [] []

@[simp]
def SemanticTypeConstructor.instantiatedWithArguments!
    : {params : List TypeParameterLayout} → {result : TypeParameterLayout} →
      SemanticTypeConstructor params result → List PER.WithLayout →
      PER.InLayout result
  | [], _, constructor, [] => constructor
  | [], _, _, _ :: _ =>
    panic! "semantic type constructor arity mismatch: too many arguments"
  | _ :: _, _, _, [] =>
    panic! "semantic type constructor arity mismatch: not enough arguments"
  | param :: _, _, constructor, ⟨layout, argument, respectsLayout⟩ :: arguments =>
    if subsumes : layout.subsumes param then
      constructor ⟨argument, respectsLayout.lift subsumes⟩
      |>.instantiatedWithArguments! arguments
    else panic! "type argument's layout does not fit its parameter's layout"

attribute [simp] _root_.List.lookup List.getElem?_cons_zero

@[simp]
def _root_.List.getDependencyCompilationUnit!
    (fullyQualifiedName : String)
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    : ModuleType SemanticTypeConstructor :=
  match dependencies.lookup fullyQualifiedName with
  | .none => panic s!"dependency compilation not found: #{fullyQualifiedName}"
  | .some refinedSignature => refinedSignature

@[simp]
def _root_.Oxbow.Model.ModulePath.resolveInScope!
    (context : List (ModuleType SemanticTypeConstructor))
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    (modulePath : ModulePath)
    : ModuleType SemanticTypeConstructor × List (ModuleType SemanticTypeConstructor) :=
  match modulePath with
  | .apply _ _ => panic! "functor applications not yet implemented"
  | .inContext deBruijn =>
    match context[deBruijn]? with
    | .none => panic s!"module de Bruijn index out of bounds: #{deBruijn} of {context.length}"
    | .some moduleType => (moduleType, context.drop (deBruijn + 1))
  | .submodule within index =>
    let (parent, outer) := within.resolveInScope! context dependencies
    match parent with
    | .signature _ present =>
      match present[index]? with
      | .some (.mod submodule) => (submodule, parent :: outer)
      | .some (.val _) | .some .typeExtension =>
        panic s!"submodule index not populated: #{index} of {present.length}"
      | .none => panic s!"submodule index out of bounds: #{index} of {present.length}"
    | .functor _ _ => panic! "functors not yet implemented"
  | .compilationUnit fullyQualifiedName =>
    (dependencies.getDependencyCompilationUnit! fullyQualifiedName, [])

@[simp]
def _root_.Oxbow.Model.ModulePath.resolve!
    (context : List (ModuleType SemanticTypeConstructor))
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    (modulePath : ModulePath) : ModuleType SemanticTypeConstructor :=
  (modulePath.resolveInScope! context dependencies).1

private abbrev OpenType := (Nat → PER.WithLayout) → PER.WithLayout

@[simp]
def _root_.Oxbow.Model.GenericOverFunctorParameters.ValType.toOpenType
    {Step} [S : StepRelation Step]
    (lookupConstructor : ModulePath → Nat → Option AnySemanticTypeConstructor) :
    ValType SemanticTypeConstructor → Option OpenType
  | .var index => .some fun vars => vars index
  | .arrow domain codomain => do
    let domain ← @domain.toOpenType Step S lookupConstructor
    let codomain ← @codomain.toOpenType Step S lookupConstructor
    .some fun vars => ⟨.generalValue,
      @PER.closure Step S (domain vars).relation (codomain vars).relation,
      PER.closure.respectsLayout⟩
  | .constr c args => do
    let ctor ← match c with
      | .predef p => .some p.structuralRelation!
      | .inModule within index => lookupConstructor within index
    let args ← args.attach.mapM (fun arg => @arg.val.toOpenType Step S lookupConstructor)
    .some fun vars =>
      let per := ctor.constructor.instantiatedWithArguments! (args.map (· vars))
      ⟨ctor.result, per.val, per.property⟩
  | .poly layout body => do
    let body ← @body.toOpenType Step S lookupConstructor
    .some fun vars =>
      let instantiate (arg : PER.InLayout layout) :=
        body (fun | 0 => ⟨layout, arg.val, arg.property⟩ | n + 1 => vars n)
      let empty := instantiate .never
      ⟨empty.layout, PER.forAll (fun arg => (instantiate arg).relation),
        .ofImplies (fun related => related .never) empty.respectsLayout⟩
  | .firstClassModule _ | .object _ _ _ | .quote _ | .product _ =>
    .none
termination_by t => sizeOf t
decreasing_by
  all_goals try decreasing_tactic
  have := List.sizeOf_lt_of_mem arg.property
  decreasing_tactic

open Lean.Order in
@[partial_fixpoint_monotone]
private theorem toOpenType_monotone {α : Type} [PartialOrder α] {Step} [S : StepRelation Step]
    (lookupConstructor : α → ModulePath → Nat → Option AnySemanticTypeConstructor)
    (h : monotone lookupConstructor) (t : ValType SemanticTypeConstructor) :
    monotone (fun x => @t.toOpenType Step S (lookupConstructor x)) := by
  induction t using (@GenericOverFunctorParameters.ValType.toOpenType.induct
      Step S (fun _ _ => none)) <;>
    simp only [GenericOverFunctorParameters.ValType.toOpenType] <;>
    repeat first
      | assumption
      | solve_by_elim
      | monotonicity
      | apply monotone_of_monotone_apply; intro _

@[simp]
def _root_.Oxbow.Model.ModuleType.getTypeConstructorInScope?
    {Step} [S : StepRelation Step]
    (outer : List (ModuleType SemanticTypeConstructor))
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    (index : Nat) (owner : ModuleType SemanticTypeConstructor) : Option AnySemanticTypeConstructor := do
  let .signature absent _ := owner | none
  let some (.typeDecl decl) := absent[index]? | none
  match decl.manifest with
  | .abstract layout constructor => return ⟨decl.params, layout, constructor⟩
  | .variant layout nConstants blocks =>
    let lookupConstructor (within : ModulePath) (index : Nat) :=
      let (target, parents) := within.resolveInScope! (owner :: outer) dependencies
      @ModuleType.getTypeConstructorInScope? Step S parents dependencies index target
    let fields ← blocks.mapM fun block => block.mapM (@·.toOpenType Step S lookupConstructor)
    return ⟨decl.params, layout, .curry decl.params fun args =>
      PER.variantInLayout layout nConstants (fields.map fun block =>
        block.map fun field => (field (fun index => args[index]!)).relation)⟩
  | .manifest _ => none
partial_fixpoint

@[simp]
def _root_.Oxbow.Model.ModuleType.getTypeConstructor!
    {Step} [S : StepRelation Step] (index : Nat) (owner : ModuleType SemanticTypeConstructor)
    (outer : List (ModuleType SemanticTypeConstructor) := [])
    (dependencies : List (String × ModuleType SemanticTypeConstructor) := []) : AnySemanticTypeConstructor :=
  (@ModuleType.getTypeConstructorInScope? Step S outer dependencies index owner).get!

@[simp]
def _root_.Oxbow.Model.GenericOverFunctorParameters.ValType.structuralRelationInScope!
    {Step} [S : StepRelation Step]
    (context : List (ModuleType SemanticTypeConstructor))
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    (typeVariables : Nat → PER.WithLayout) (type : ValType SemanticTypeConstructor) : PER.WithLayout :=
  let lookupConstructor (within : ModulePath) (index : Nat) :=
    let (owner, outer) := within.resolveInScope! context dependencies
    @ModuleType.getTypeConstructorInScope? Step S outer dependencies index owner
  (@type.toOpenType Step S lookupConstructor).get! typeVariables

@[simp]
def _root_.Oxbow.Model.LawClause.toProp (Step : Expr → Expr → Prop)
    : LawClause (PER Value) → Prop
  | .evaluatesToTrue condition =>
    PER.boolean.RelatesExpressionsAfterReduction Step condition (.imm 1)
  | .comparesEqual relation lhs rhs =>
    relation.RelatesExpressionsAfterReduction Step lhs rhs

private theorem sizeOf_le_sizeOf_map {α β} [SizeOf α] [SizeOf β]
    {f : α → β} {xs : List α} (h : ∀ x ∈ xs, sizeOf x ≤ sizeOf (f x)) :
    sizeOf xs ≤ sizeOf (xs.map f) := by
  induction xs with
  | nil => simp
  | cons x xs ih =>
    have headBound := h x (List.mem_cons_self ..)
    have tailBound := ih (fun y hy => h y (List.mem_cons_of_mem _ hy))
    simp only [List.map_cons, List.cons.sizeOf_spec]
    omega

private theorem sizeOf_le_sizeOf_parameterize (s : ModuleType SemanticTypeConstructor) :
    sizeOf s ≤ sizeOf s.parameterize := by
  apply GenericOverFunctorParameters.ModuleType.parameterize.induct
    (fun x => sizeOf x ≤ sizeOf x.parameterize)
    (fun x => sizeOf x ≤ sizeOf x.parameterize)
    (fun x => sizeOf x ≤ sizeOf x.parameterize)
    (fun x => sizeOf x ≤ sizeOf x.parameterize)
    (fun x => sizeOf x ≤ sizeOf x.parameterize)
    (fun _ x => sizeOf x ≤ sizeOf x.parameterize)
    (fun xs => sizeOf xs ≤ sizeOf xs.parameterize)
    (fun x => sizeOf x ≤ sizeOf x.parameterize)
    (fun x => sizeOf x ≤ sizeOf x.parameterize)
  all_goals intros
  all_goals try cases ‹TypeConstr SemanticTypeConstructor›
  all_goals try cases ‹Option (ValType SemanticTypeConstructor)›
  all_goals simp_all
  all_goals repeat first
    | assumption
    | exact Nat.le_refl _
    | apply Nat.add_le_add
    | apply sizeOf_le_sizeOf_map

mutual
  @[simp]
  def _root_.Oxbow.Model.GenericOverFunctorParameters.ModuleType.structuralRelationInScope!
      {Step} [S : StepRelation Step]
      (context : List (ModuleType SemanticTypeConstructor))
      (dependencies : List (String × ModuleType SemanticTypeConstructor))
      (userSuppliedRefinedSignature : ModuleType SemanticTypeConstructor)
      : PER Value :=
    match userSuppliedRefinedSignature with
    | .signature absent present =>
      let context := userSuppliedRefinedSignature :: context
      PER.emptyList
      |> present.foldr
           (@·.structuralRelationInScope! Step S context dependencies
            |> PER.cons)
      |> PER.moduleRuntimeBlock
      |> absent.foldr
           (fun item tail =>
              let opt :=
                @item.structuralRelationInScope! Step S context dependencies
              match opt with
              | .some head => PER.refine head tail
              | .none => tail)
    | .functor (.applicative parameterModuleType) result =>
      PER.forAllWhere
        (fun (functorParameter : ModuleType _) =>
          functorParameter.validWrtExtraction parameterModuleType)
        (fun functorParameter _functorParameterInhabitsItsModuleType =>
          let moduleContainingOnlyParameter : ModuleType _ :=
            .signature (absent := []) (present := [.mod functorParameter])
          @PER.closure Step S
            (@functorParameter.structuralRelationInScope! Step S
              context
              dependencies)
            (@result.structuralRelationInScope! Step S
              (moduleContainingOnlyParameter :: context)
              dependencies))
    | .functor .generative _ =>
      panic! "generative functors not yet implemented"
  termination_by (dependencies.length, sizeOf userSuppliedRefinedSignature, 0)
  decreasing_by
    all_goals try decreasing_tactic
    have :=
      _functorParameterInhabitsItsModuleType ▸
        sizeOf_le_sizeOf_parameterize functorParameter
    decreasing_tactic

  @[simp]
  def _root_.Oxbow.Model.GenericOverFunctorParameters.ModuleItemAbsentAtRuntime.structuralRelationInScope!
      {Step} [S : StepRelation Step]
      (context : List (ModuleType SemanticTypeConstructor))
      (dependencies : List (String × ModuleType SemanticTypeConstructor))
      : ModuleItemAbsentAtRuntime SemanticTypeConstructor →
        Option (Value → Prop)
    | .law decl =>
      match decl.flag with
      | .provable =>
        .some (@decl.structuralRelationInScope! Step S context dependencies)
      | .testable => .none
    | .erased | .typeDecl _ => .none
  termination_by item => (dependencies.length, sizeOf item, 0)

  @[simp]
  def _root_.Oxbow.Model.GenericOverFunctorParameters.ModuleItemPresentAtRuntime.structuralRelationInScope!
      {Step} [S : StepRelation Step]
      (context : List (ModuleType SemanticTypeConstructor))
      (dependencies : List (String × ModuleType SemanticTypeConstructor))
      : ModuleItemPresentAtRuntime SemanticTypeConstructor → PER Value
    | .typeExtension => panic! "type extensions not yet implemented"
    | .mod m => @m.structuralRelationInScope! Step S context dependencies
    | .val v =>
      let panicOnFreeTypeVariables (deBruijn : Nat) : PER.WithLayout :=
        panic! s!"free type variable in a value declaration: #{deBruijn}"
      (@v.structuralRelationInScope! Step S context dependencies
        panicOnFreeTypeVariables).relation
  termination_by item => (dependencies.length, sizeOf item, 0)

  @[simp]
  def _root_.Oxbow.Model.GenericOverFunctorParameters.LawDecl.structuralRelationInScope!
      {Step} [S : StepRelation Step]
      (context : List (ModuleType SemanticTypeConstructor))
      (dependencies : List (String × ModuleType SemanticTypeConstructor))
      (law : LawDecl SemanticTypeConstructor)
      : Value → Prop :=
    Value.predicateOnValuesInBlock
      (fun moduleBlockValues =>
        ∀ typeVariables :
          (deBruijn : Nat) →
            PER.InLayout
              (law.typeParameterLayouts[deBruijn]?.getD .layoutPolymorphic),
        @law.toProp! Step S context dependencies
          (fun deBruijn =>
            ⟨_, (typeVariables deBruijn).val, (typeVariables deBruijn).property⟩)
          moduleBlockValues)
  termination_by (dependencies.length, sizeOf law, 1)

  @[simp]
  def _root_.Oxbow.Model.LawDecl.toProp!
      {Step} [S : StepRelation Step]
      (context : List (ModuleType SemanticTypeConstructor))
      (dependencies : List (String × ModuleType SemanticTypeConstructor))
      (typeVariables : Nat → PER.WithLayout)
      (moduleBlockValues : List Value)
      : LawDecl SemanticTypeConstructor → Prop
    | { params, assumptions, conclusion, .. } =>
      @params.toProp! Step S context dependencies typeVariables
        moduleBlockValues
        (assumptions.map
          (@·.structuralRelationInScope! Step S context dependencies
            typeVariables))
        (@conclusion.structuralRelationInScope! Step S context dependencies
          typeVariables)
  termination_by law => (dependencies.length, sizeOf law, 0)

  @[simp]
  def _root_.Oxbow.Model.LawClause.structuralRelationInScope!
      {Step} [S : StepRelation Step]
      (context : List (ModuleType SemanticTypeConstructor))
      (dependencies : List (String × ModuleType SemanticTypeConstructor))
      (typeVariables : Nat → PER.WithLayout)
      : LawClause (ValType SemanticTypeConstructor) → LawClause (PER Value)
    | .evaluatesToTrue condition => .evaluatesToTrue condition
    | .comparesEqual typeOfLhsAndRhs lhs rhs =>
      .comparesEqual
        (@typeOfLhsAndRhs.structuralRelationInScope! Step S context dependencies
          typeVariables).relation
        lhs rhs

  @[simp]
  def _root_.List.toProp!
      {Step} [S : StepRelation Step]
      (params : List (ValType SemanticTypeConstructor))
      (context : List (ModuleType SemanticTypeConstructor))
      (dependencies : List (String × ModuleType SemanticTypeConstructor))
      (typeVariables : Nat → PER.WithLayout)
      (moduleBlockValues : List Value)
      (assumptions : List (LawClause (PER Value)))
      (conclusion : LawClause (PER Value))
      : Prop :=
    match params with
    | paramType :: tailParams =>
      let paramSemanticType : PER Value :=
        (@paramType.structuralRelationInScope! Step S context dependencies
          typeVariables).relation
      let deBruijn := tailParams.length
      ∀ param : Value, (wellTyped : paramSemanticType.eq param param) →
      ∀ layout : Layout, (layoutCanRepresentParam : layout.CanRepresent param) →
      let substitute := Expr.substitute param layoutCanRepresentParam deBruijn
      @tailParams.toProp! Step S context dependencies typeVariables
        moduleBlockValues
        (assumptions.map (·.mapExprs substitute))
        (conclusion.mapExprs substitute)
    | [] =>
      let moduleBlockValuesWithAnyLayout : List ValueInLayout :=
        moduleBlockValues.map
          (fun value =>
            { value, layout := .top, layoutCanRepresentValue := .top })
      let withinModule := Expr.substituteAll moduleBlockValuesWithAnyLayout
      ∀ dependencyValues₁ dependencyValues₂ : List (String × Value),
      (dependencyValuesRelated :
        @dependencies.DependencyValuesRelated Step S dependencyValues₁
          dependencyValues₂) →
      let holds (clause : LawClause (PER Value)) : Prop :=
        clause.mapSides
          (fun e => (withinModule e).substituteCompilationUnits! dependencyValues₁)
          (fun e => (withinModule e).substituteCompilationUnits! dependencyValues₂)
        |>.toProp Step
      assumptions.foldr
        (fun assumption conclusion => (holds assumption → conclusion))
        (holds conclusion)
  termination_by (dependencies.length, sizeOf params, 0)

  @[simp]
  def _root_.List.DependencyValuesRelated
      {Step} [S : StepRelation Step]
      : (dependencies : List (String × ModuleType SemanticTypeConstructor)) →
        (dependencyValues₁ dependencyValues₂ : List (String × Value)) → Prop
    | [], [], [] => True
    | (name₀, refinedSignature) :: earlier,
      (name₁, v₁) :: dependencyValues₁,
      (name₂, v₂) :: dependencyValues₂ =>
      name₀ = name₁ ∧ name₁ = name₂ ∧
      (@refinedSignature.structuralRelationInScope! Step S [] earlier).eq v₁ v₂ ∧
      @earlier.DependencyValuesRelated Step S dependencyValues₁ dependencyValues₂
    | _, _, _ => False
  termination_by dependencies _ _ => (dependencies.length, 0, 0)
end

namespace Oxbow.Model
export _root_.Oxbow.Model.GenericOverFunctorParameters
  (ModuleType.structuralRelationInScope!
   ModuleItemAbsentAtRuntime.structuralRelationInScope!
   ModuleItemPresentAtRuntime.structuralRelationInScope!
   ValType.structuralRelationInScope!
   LawDecl.structuralRelationInScope!)
end Oxbow.Model

theorem _root_.List.DependencyValuesRelated.nil
    {Step} [S : StepRelation Step]
    {dependencyValues₁ dependencyValues₂ : List (String × Value)}
    (related : @List.DependencyValuesRelated Step S [] dependencyValues₁ dependencyValues₂)
    : dependencyValues₁ = [] ∧ dependencyValues₂ = [] := by
  match dependencyValues₁, dependencyValues₂, related with
  | [], [], _ => exact ⟨rfl, rfl⟩
  | _ :: _, _, related | [], _ :: _, related =>
    unfold List.DependencyValuesRelated at related; exact related.elim

theorem _root_.List.DependencyValuesRelated.cons
    {Step} [S : StepRelation Step]
    {name : String} {refinedSignature : ModuleType SemanticTypeConstructor}
    {earlier : List (String × ModuleType SemanticTypeConstructor)}
    {dependencyValues₁ dependencyValues₂ : List (String × Value)}
    (related :
      @List.DependencyValuesRelated Step S ((name, refinedSignature) :: earlier)
        dependencyValues₁ dependencyValues₂)
    : ∃ v₁ tail₁ v₂ tail₂,
        dependencyValues₁ = (name, v₁) :: tail₁ ∧
        dependencyValues₂ = (name, v₂) :: tail₂ ∧
        (@refinedSignature.structuralRelationInScope! Step S [] earlier).eq v₁ v₂ ∧
        @earlier.DependencyValuesRelated Step S tail₁ tail₂ := by
  match dependencyValues₁, dependencyValues₂, related with
  | (_, v₁) :: tail₁, (_, v₂) :: tail₂, related =>
    unfold List.DependencyValuesRelated at related
    obtain ⟨rfl, rfl, valuesRelated, tailsRelated⟩ := related
    exact ⟨v₁, tail₁, v₂, tail₂, rfl, rfl, valuesRelated, tailsRelated⟩
  | [], _, related | _ :: _, [], related =>
    unfold List.DependencyValuesRelated at related; exact related.elim

theorem _root_.List.DependencyValuesRelated.symmetric
    {Step} [S : StepRelation Step]
    {dependencies : List (String × ModuleType SemanticTypeConstructor)}
    {dependencyValues₁ dependencyValues₂ : List (String × Value)}
    (related :
      @dependencies.DependencyValuesRelated Step S dependencyValues₁ dependencyValues₂)
    : @dependencies.DependencyValuesRelated Step S dependencyValues₂ dependencyValues₁ := by
  induction dependencies generalizing dependencyValues₁ dependencyValues₂ with
  | nil =>
    obtain ⟨rfl, rfl⟩ := related.nil
    unfold List.DependencyValuesRelated; trivial
  | cons dependency earlier tailsSymmetric =>
    obtain ⟨name, refinedSignature⟩ := dependency
    obtain ⟨v₁, tail₁, v₂, tail₂, rfl, rfl, valuesRelated, tailsRelated⟩ := related.cons
    unfold List.DependencyValuesRelated
    exact ⟨rfl, rfl, PER.symmetric _ valuesRelated, tailsSymmetric tailsRelated⟩

theorem _root_.List.DependencyValuesRelated.left
    {Step} [S : StepRelation Step]
    {dependencies : List (String × ModuleType SemanticTypeConstructor)}
    {dependencyValues₁ dependencyValues₂ : List (String × Value)}
    (related :
      @dependencies.DependencyValuesRelated Step S dependencyValues₁ dependencyValues₂)
    : @dependencies.DependencyValuesRelated Step S dependencyValues₁ dependencyValues₁ := by
  induction dependencies generalizing dependencyValues₁ dependencyValues₂ with
  | nil =>
    obtain ⟨rfl, rfl⟩ := related.nil
    unfold List.DependencyValuesRelated; trivial
  | cons dependency earlier tailsLeft =>
    obtain ⟨name, refinedSignature⟩ := dependency
    obtain ⟨v₁, tail₁, v₂, tail₂, rfl, rfl, valuesRelated, tailsRelated⟩ := related.cons
    unfold List.DependencyValuesRelated
    exact
      ⟨rfl, rfl, PER.transitive _ valuesRelated (PER.symmetric _ valuesRelated),
        tailsLeft tailsRelated⟩

theorem _root_.List.DependencyValuesRelated.right
    {Step} [S : StepRelation Step]
    {dependencies : List (String × ModuleType SemanticTypeConstructor)}
    {dependencyValues₁ dependencyValues₂ : List (String × Value)}
    (related :
      @dependencies.DependencyValuesRelated Step S dependencyValues₁ dependencyValues₂)
    : @dependencies.DependencyValuesRelated Step S dependencyValues₂ dependencyValues₂ :=
  related.symmetric.left

theorem Oxbow.SemanticTypes.PER.cons.lengths
    {α : Type} {items : List α} {relation : α → PER Value} {fields₁ fields₂ : List Value}
    (related :
      (items.foldr (fun item => PER.cons (relation item)) PER.emptyList).eq
        fields₁ fields₂)
    : fields₁.length = items.length ∧ fields₂.length = items.length := by
  induction items generalizing fields₁ fields₂ with
  | nil => cases related; exact ⟨rfl, rfl⟩
  | cons item items lengths =>
    cases related with
    | cons _ tails =>
      obtain ⟨length₁, length₂⟩ := lengths tails
      exact ⟨congrArg (· + 1) length₁, congrArg (· + 1) length₂⟩

theorem _root_.Oxbow.Model.ModuleType.structuralRelationInScope!.moduleBlock
    {Step : Expr → Expr → Prop} [S : StepRelation Step]
    {context : List (ModuleType SemanticTypeConstructor)}
    {dependencies : List (String × ModuleType SemanticTypeConstructor)}
    {absent : List (ModuleItemAbsentAtRuntime SemanticTypeConstructor)}
    {present : List (ModuleItemPresentAtRuntime SemanticTypeConstructor)}
    {v₁ v₂ : Value}
    (related :
      (@ModuleType.structuralRelationInScope! Step S context dependencies
        (.signature absent present)).eq v₁ v₂)
    : ∃ fields₁ fields₂,
        v₁ =
          .block (.noMutableFields { tag := 0, contents := .values fields₁ }) ∧
        v₂ =
          .block (.noMutableFields { tag := 0, contents := .values fields₂ }) ∧
        fields₁.length = present.length ∧
        fields₂.length = present.length := by
  rw [ModuleType.structuralRelationInScope!] at related
  generalize
    ModuleType.signature absent present :: context = innerContext at related
  induction absent with
  | nil =>
    cases related with
    | moduleRuntimeBlock fieldsRelated =>
      exact ⟨_, _, rfl, rfl, PER.cons.lengths fieldsRelated⟩
  | cons item absent stripped =>
    simp only [List.foldr] at related
    split at related
    · exact stripped related.1
    · exact stripped related

@[simp]
def _root_.Oxbow.Model.ModuleType.structuralRelation!
    {Step} [S : StepRelation Step]
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    (userSuppliedRefinedSignature : ModuleType SemanticTypeConstructor)
    : PER Value :=
  @userSuppliedRefinedSignature.structuralRelationInScope! Step S [] dependencies

@[simp]
def _root_.List.enforceModularity
    (dependencySignatures : List (String × ModuleType Parametric))
    (withRefinedSignatures
      : (refinedSignatures
          : List (String × ModuleType SemanticTypeConstructor)) →
        Prop)
    : Prop :=
  {refinedSignatures : List (String × ModuleType SemanticTypeConstructor)} →
  (signaturesRefineDependencies
      : refinedSignatures.ForAllPairs
          (fun ⟨name₁, semantic⟩ ⟨name₂, parametric⟩ =>
            name₁ = name₂ ∧
            ModuleType.validWrtExtraction semantic parametric)
          dependencySignatures) →
  withRefinedSignatures refinedSignatures

@[simp]
def _root_.List.enforceModularityAndPartialEquivalence {T : Type u}
    (dependencySignatures : List (String × ModuleType Parametric))
    (withRefinedSignatures
      : (refinedSignatures
          : List (String × ModuleType SemanticTypeConstructor)) →
        PER T)
    : PER T :=
  PER.forAllWhere
    (fun
        {refinedSignatures
          : List (String × ModuleType SemanticTypeConstructor)} =>
      refinedSignatures.ForAllPairs
        (fun ⟨name₁, semantic⟩ ⟨name₂, parametric⟩ =>
          name₁ = name₂ ∧
          ModuleType.validWrtExtraction semantic parametric)
        dependencySignatures)
    (fun signatures _ => withRefinedSignatures signatures)

@[simp]
def _root_.List.forAllDependencyValues
    {Step : Expr → Expr → Prop} [S : StepRelation Step]
    (dependencySignatures : List (String × ModuleType Parametric))
    (withDependencies : (dependencies : List (String × Value)) → Prop)
    : Prop :=
  dependencySignatures.enforceModularity fun refinedSignatures =>
  let context := refinedSignatures.reverse
  {dependencies : List (String × Value)} →
  (dependenciesInhabitTheirSignatures
      : @context.DependencyValuesRelated Step S dependencies dependencies) →
  withDependencies dependencies

@[simp]
def _root_.List.enforceRepresentationInvariance
    {Step : Expr → Expr → Prop} [S : StepRelation Step]
    (dependencySignatures : List (String × ModuleType Parametric))
    (withDependencies
      : (context : List (String × ModuleType SemanticTypeConstructor)) →
        (dependencies₁ dependencies₂ : List (String × Value)) →
        Prop)
    : Prop :=
  dependencySignatures.enforceModularity fun refinedSignatures =>
  let context := refinedSignatures.reverse
  {dependencies₁ dependencies₂ : List (String × Value)} →
  (dependenciesInhabitTheirSignatures
      : @context.DependencyValuesRelated Step S dependencies₁ dependencies₂) →
  withDependencies context dependencies₁ dependencies₂

@[simp]
def _root_.Oxbow.Model.Expr.wellTyped
    (refinedInterface : ModuleType SemanticTypeConstructor)
    (dependencySignatures : List (String × ModuleType Parametric))
    (implementationWithoutDependencies : Expr)
    : Prop :=
  {Step : Expr → Expr → Prop} → [S : StepRelation Step] →
  @dependencySignatures.enforceRepresentationInvariance Step S
    (fun context dependencies₁ dependencies₂ =>
      let implementation₁ :=
        implementationWithoutDependencies.substituteCompilationUnits!
          dependencies₁
      let implementation₂ :=
        implementationWithoutDependencies.substituteCompilationUnits!
          dependencies₂
      (v₁ : Value) → (reduction₁ : Reduce Step implementation₁ v₁) →
      (v₂ : Value) → (reduction₂ : Reduce Step implementation₂ v₂) →
      (@refinedInterface.structuralRelation! Step S context).eq v₁ v₂)

@[simp]
def _root_.Oxbow.Model.Expr.mustReduceTo
    (expectedValue : Value)
    (dependencySignatures : List (String × ModuleType Parametric))
    (implementationWithoutDependencies : Expr)
    : Prop :=
  {Step : Expr → Expr → Prop} → [S : StepRelation Step] →
  @dependencySignatures.forAllDependencyValues Step S
    (fun dependencies =>
      let implementation :=
        implementationWithoutDependencies.substituteCompilationUnits!
          dependencies
      Reduce Step implementation expectedValue)
