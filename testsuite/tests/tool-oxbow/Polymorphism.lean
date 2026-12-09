import extracted_oxcaml_polymorphism
import Oxbow.SemanticTypes
open Oxbow.Extracted
open Oxbow.Model
open Oxbow.Reduction
open Oxbow.SemanticTypes

@[simp]
def either : ModulePath := .compilationUnit "Stdlib__Either"

private abbrev eitherLayout : TypeParameterLayout :=
  .fixedLayout (.value ⟨.variant [⟨1, .undetermined⟩, ⟨0, .undetermined⟩] [], .nonNull⟩)

private abbrev eitherRelation (a b : PER Value) :=
  (PER.variantInLayout eitherLayout 0 [[a], [b]]).val

private theorem refinesVar {v : ValType SemanticTypeConstructor} {n : Nat}
    (h : v.parameterize = .var n) : v = .var n := by
  cases v <;> simp_all
  case object _ _ rest => cases rest <;> simp_all

private theorem eitherLookup {Step} [S : StepRelation Step] :
    Polymorphism.dependencies.enforceModularity fun refined =>
      let deps := refined.reverse
      let owner := either.resolve! [] deps
      @ModuleType.getTypeConstructorInScope? Step S [] deps 0 owner =
        some ⟨[.layoutPolymorphic, .layoutPolymorphic], eitherLayout,
          fun a b => PER.variantInLayout eitherLayout 0 [[a.val], [b.val]]⟩ := by
  intro refined valid
  iterate 2 cases valid; rename_i _ _ _ valid
  cases valid with | @cons entry _ refines _ _ last =>
  cases last
  obtain ⟨name, sig⟩ := entry
  obtain ⟨rfl, refines⟩ := refines
  cases sig with simp at refines | signature absent present =>
  obtain ⟨absentEq, _⟩ := refines
  cases absent with simp at absentEq | cons item rest =>
  cases rest with simp at absentEq | nil =>
  cases item with simp at absentEq | typeDecl decl =>
  obtain ⟨params, manifest⟩ := decl
  simp at absentEq
  obtain ⟨rfl, manifestEq⟩ := absentEq
  cases manifest with simp at manifestEq | variant layout n blocks =>
  obtain ⟨rfl, rfl, blocksEq⟩ := manifestEq
  obtain ⟨left, tail, rfl, leftEq, tailEq⟩ := List.map_eq_cons_iff.mp blocksEq
  obtain ⟨right, rfl, rightEq⟩ := List.map_eq_singleton_iff.mp tailEq
  obtain ⟨a, rfl, ha⟩ := List.map_eq_singleton_iff.mp leftEq
  obtain ⟨b, rfl, hb⟩ := List.map_eq_singleton_iff.mp rightEq
  cases refinesVar ha
  cases refinesVar hb
  dsimp [either, ModulePath.resolve!, ModulePath.resolveInScope!,
    List.getDependencyCompilationUnit!, List.reverse, List.reverseAux, List.lookup]
  rw [ModuleType.getTypeConstructorInScope?.eq_1]
  simp [SemanticTypeConstructor.curry, eitherLayout]

private abbrev left (x : Value) : Value := .tagZeroImmutableBlock [x]
private abbrev right (x : Value) : Value := .block (.noMutableFields ⟨1, .values [x]⟩)

private theorem eitherRelated {a b : PER Value} {x y : Value} :
    (eitherRelation a b).eq x y ↔
      (∃ u v, x = left u ∧ y = left v ∧ a.eq u v) ∨
      (∃ u v, x = right u ∧ y = right v ∧ b.eq u v) := by
  constructor
  · rintro ⟨variants, _, _⟩
    cases variants with
    | immediate invalid => exact (Nat.not_lt_zero _ invalid).elim
    | @block tag _ xs ys fields =>
      by_cases isLeft : tag = 0
      · subst tag
        cases fields with | cons head tail => cases tail; exact .inl ⟨_, _, rfl, rfl, head⟩
      by_cases isRight : tag = 1
      · subst tag
        cases fields with | cons head tail => cases tail; exact .inr ⟨_, _, rfl, rfl, head⟩
      have notZero : tag.toNat ≠ 0 := fun h => isLeft (UInt8.toNat_inj.mp h)
      have notOne : tag.toNat ≠ 1 := fun h => isRight (UInt8.toNat_inj.mp h)
      have absent : [[a], [b]][tag.toNat]? = none := List.getElem?_eq_none (by simp; omega)
      simp [absent, PER.never] at fields
  · rintro (⟨u, v, rfl, rfl, payload⟩ | ⟨u, v, rfl, rfl, payload⟩)
    all_goals
      refine ⟨.block rfl (.cons payload .emptyList), ?lhsFitsLayout, ?rhsFitsLayout⟩
      case lhsFitsLayout | rhsFitsLayout =>
        exact .value (.nonNull (.variantBlock (by simp)
          (.representableTagAndShape .undetermined rfl)))

private theorem generalValueCases {x : Value} (fits : Layout.genVal.CanRepresent x) :
    (∃ imm, x = .immediate imm) ∨ (∃ block, x = .block (.noMutableFields block)) := by
  cases fits with | value kind => cases kind with | nonNull nonNull =>
    cases nonNull with
    | generalValueImmediate => exact .inl ⟨_, rfl⟩
    | generalValueBlock => exact .inr ⟨_, rfl⟩

abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  let t : ModuleItemAbsentAtRuntime _ :=
    .typeDecl (.mk [.genVal] (.abstract .genVal .parametric))
  let x : ModuleItemPresentAtRuntime _ :=
    .val
      (.poly .genVal
        (.constr (.inModule either 0)
          [ .constr (.inModule (.inContext 0) 0) [.var 0]
          , .constr (.inModule (.inContext 0) 0) [.var 0]
          ]))
  let functorArgumentX : ModuleType Parametric :=
    .signature (absent := [t]) (present := [x])
  let y : ModuleItemPresentAtRuntime _ :=
    .val
      (.poly .genVal
        (.poly .genVal
          (.constr (.inModule either 0)
            [ .constr
                (.inModule (.submodule (.inContext 1) 0) 0)
                [.var 0]
            , .constr
                (.inModule (.submodule (.inContext 1) 0) 0)
                [.var 1]
            ])))
  let m : ModuleItemPresentAtRuntime _ :=
    .mod
      (.functor
        (.applicative functorArgumentX)
        (.signature (absent := []) (present := [y])))
  .signature
    (absent := [])
    (present := [m])

example
    : refinedInterface.validWrtExtraction
        Polymorphism.interface := by simp

example
    : Polymorphism.implementation.wellTyped
        refinedInterface
        Polymorphism.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  have reduction : Reduce Step Polymorphism.implementation _ :=
    Expr.reduceToValueWithFuel?.refinesReduction (fuel := 3) rfl
  cases S.deterministic reduction₁ reduction
  cases S.deterministic reduction₂ reduction
  clear reduction₁ reduction₂ reduction
  simp
  constructor
  constructor
  case tailSatisfiesRelation => constructor
  intro functorParameter functorParameterInhabitsItsModuleType; simp
  cases functorParameter with simp at functorParameterInhabitsItsModuleType | @signature absents presents =>
  obtain ⟨⟨absent, ⟨absentEq, absentParameterizeEq⟩⟩, ⟨present, ⟨presentEq, presentParameterizeEq⟩⟩⟩ := functorParameterInhabitsItsModuleType
  subst absentEq presentEq
  cases absent with simp at absentParameterizeEq | @typeDecl absent =>
  cases absent with simp at absentParameterizeEq | @mk parameterLayouts absent =>
  obtain ⟨rfl, absentParameterizeEq⟩ := absentParameterizeEq
  cases absent with simp at absentParameterizeEq | @abstract layout _ t =>
  obtain ⟨rfl, absentParameterizeEq⟩ := absentParameterizeEq; clear absentParameterizeEq
  cases present with simp at presentParameterizeEq | @val present =>
  cases present with try simp at presentParameterizeEq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at presentParameterizeEq
  | @poly layout present =>
  obtain ⟨rfl, presentParameterizeEq⟩ := presentParameterizeEq
  cases present with try simp at presentParameterizeEq
  | @object _ _ rest => cases rest <;> simp at presentParameterizeEq
  | @constr typeConstr types =>
  cases typeConstr with simp at presentParameterizeEq | @inModule within index =>
  obtain ⟨⟨rfl, rfl⟩, presentParameterizeEq⟩ := presentParameterizeEq
  cases types with simp at presentParameterizeEq | @cons type₁ types =>
  cases types with simp at presentParameterizeEq | @cons type₂ types =>
  cases types with simp at presentParameterizeEq | @nil =>
  obtain ⟨type₁Eq, type₂Eq⟩ := presentParameterizeEq
  cases type₁ with try simp at type₁Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₁Eq
  | @constr typeConstr types =>
  cases typeConstr with simp at type₁Eq | @inModule within index =>
  obtain ⟨⟨rfl, rfl⟩, ⟨type₁, ⟨rfl, type₁Eq⟩⟩⟩ := type₁Eq
  cases type₁ with try simp at type₁Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₁Eq
  | @var deBruijn =>
  subst type₁Eq
  cases type₂ with try simp at type₂Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₂Eq
  | @constr typeConstr types =>
  cases typeConstr with simp at type₂Eq | @inModule within index =>
  obtain ⟨⟨rfl, rfl⟩, ⟨type₂, ⟨rfl, type₂Eq⟩⟩⟩ := type₂Eq
  cases type₂ with try simp at type₂Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₂Eq
  | @var deBruijn =>
  subst type₂Eq
  /- phew -/
  constructor
  constructor
  case domainRespectsLayout =>
    intro lhs rhs related
    simp at related
    cases related
    exact .value (.nonNull .generalValueBlock)
  have eitherFound := @eitherLookup Step S refinedSignatures signaturesRefineDependencies
  simp at eitherFound; simp [eitherFound]; clear eitherFound
  intro a b related
  cases related with | @moduleRuntimeBlock fields₁ fields₂ fields =>
  cases fields with | @cons input₁ input₂ inputRelated tail₁ tail₂ tail =>
  cases tail
  exists Value.tagZeroImmutableBlock [input₁], Value.tagZeroImmutableBlock [input₂]
  refine ⟨?firstRunReduces, ?secondRunReduces, .moduleRuntimeBlock (.cons ?exportsRelated .emptyList)⟩
  case exportsRelated =>
    intro rightType leftType
    apply eitherRelated.mpr
    rcases eitherRelated.mp (inputRelated leftType) with leftCase | ⟨u, v, rfl, rfl, _⟩
    · exact .inl leftCase
    · rcases eitherRelated.mp (inputRelated rightType) with ⟨_, _, tagsDisagree, _, _⟩ | rightCase
      · cases tagsDisagree
      · exact .inr rightCase
  case firstRunReduces | secondRunReduces =>
    rcases eitherRelated.mp (inputRelated .never) with
      ⟨u, v, rfl, rfl, payload⟩ | ⟨u, v, rfl, rfl, payload⟩
    all_goals
      have lhsFits := (t .never).property payload
      have rhsFits := (t .never).property ((t .never).val.symmetric payload)
      rcases generalValueCases lhsFits with ⟨_, rfl⟩ | ⟨_, rfl⟩ <;>
        rcases generalValueCases rhsFits with ⟨_, rfl⟩ | ⟨_, rfl⟩ <;>
        exact Expr.reduceToValueWithFuel?.refinesReduction (fuel := 12) rfl
