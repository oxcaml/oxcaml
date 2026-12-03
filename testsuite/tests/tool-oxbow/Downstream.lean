import extracted_oxcaml_downstream
import Oxbow.SemanticTypes
open Oxbow.SemanticTypes
open Oxbow.Model
open Oxbow.Reduction

abbrev expectedInterface : ModuleType Parametric :=
  let even : ModulePath := .compilationUnit "Even"
  let t : ValType _ := .constr (.inModule even 0) []
  let t_option : ValType _ := .constr (.predef .option) [t]

  .signature (absent := []) (present := [.val t_option])

abbrev optionLayout : Layout :=
  .value
    { nonNull :=
        .variant
          [ { tag := 0
            , shape := .uniform [{ nonNull := .generalValue, nullability := .nonNull }]
            } ]
          [⟨0⟩]
    , nullability := .nonNull }

abbrev expectedImplementation : Expr :=
  let even : Expr := .compilationUnit "Even"
  let create : Expr := .field even 0
  let three : Expr := .imm 3

  .letBinding optionLayout
    (.apply create three)
    (.apply (.primitive (.makeBlock .immutable 1 0)) (.var 0))

/-
abbrev expectedDependencies : List (String × ModuleType Parametric) :=
  [("Even", Oxbow.Extracted.Even.interface)]

example : Oxbow.Extracted.Downstream.dependencies = expectedDependencies := by rfl
-/

example : Oxbow.Extracted.Downstream.interface = expectedInterface := by rfl
example : Oxbow.Extracted.Downstream.implementation = expectedImplementation := by rfl

abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  .signature
    (absent := [])
    (present := [
      .val
        (.constr
          (.predef .option)
          [.constr (.inModule (.compilationUnit "Even") 0) []]),
    ])

example
    : refinedInterface.validWrtExtraction
        Oxbow.Extracted.Downstream.interface := by simp

@[simp]
abbrev expectedRelation : PER Value :=
  Oxbow.Extracted.Downstream.dependencies.enforceModularityAndPartialEquivalence
    fun refinedSignatures =>
      let context := refinedSignatures.toContext!
      let even := context.getDependencyCompilationUnit! "Even"
      let { constructor := even_t, .. } := even.getTypeConstructor! 0
      PER.moduleRuntimeBlock
        (PER.cons
          (PER.option (even_t.instantiatedWithArguments! []).val)
          PER.emptyList)

abbrev actualRelation {Step} [S : StepRelation Step] : PER Value :=
  Oxbow.Extracted.Downstream.dependencies.enforceModularityAndPartialEquivalence
    (fun refinedSignatures =>
      @refinedInterface.structuralRelation! Step S refinedSignatures.toContext!)

example {Step} [S : StepRelation Step]
    : @actualRelation Step S = @expectedRelation := by simp

abbrev evenTLayout : Layout :=
  .value { nonNull := .generalValue, nullability := .nonNull }

theorem optionLayoutCanRepresentOption
    {evenT : PER Value} (evenTRespectsLayout : evenT.RespectsLayout evenTLayout)
    {opt₁ opt₂} (related : (PER.option evenT).eq opt₁ opt₂)
    : optionLayout.CanRepresent opt₁ := by
  cases related with
  | none => exact .value (.nonNull (.variantImmediate (by simp)))
  | some contentsRelated =>
    cases evenTRespectsLayout contentsRelated with | value contentsRepresentable =>
    exact
      .value
        (.nonNull
          (.variantBlock (by simp)
            (.representableTagAndShape
              (.uniform (.cons contentsRepresentable .nil))
              rfl)))

theorem implementationReducesToBlock
    {Step} [S : StepRelation Step] {createLayout createBody rest threeOpt}
    {dependencies : List (String × Value)}
    (evenFound :
      dependencies.lookup "Even" =
        .some (.tagZeroImmutableBlock (.closure createLayout createBody :: rest)))
    (threeRepresentable : createLayout.CanRepresent (.immediate ⟨3⟩))
    (createReduces :
      Reduce Step
        (createBody.substitute (.immediate ⟨3⟩) threeRepresentable)
        threeOpt)
    (threeOptRepresentable : optionLayout.CanRepresent threeOpt)
    : Reduce Step
        (Oxbow.Extracted.Downstream.implementation.substituteCompilationUnits!
          dependencies)
        (.tagZeroImmutableBlock [threeOpt]) := by
  simp [evenFound]
  apply Reduce.step; apply S.letBinding; apply S.applyFunc; apply S.fieldValues; rfl
  apply Reduce.step; apply S.letBinding; apply S.applyValues threeRepresentable
  apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps createReduces) _)
  apply Reduce.step; apply S.letBindingValue threeOptRepresentable
  apply Reduce.step; apply S.makeBlock; rfl
  exact .alreadyReduced

example
    : Oxbow.Extracted.Downstream.implementation.wellTyped
        refinedInterface
        Oxbow.Extracted.Downstream.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  iterate 12
    cases signaturesRefineDependencies
    rename_i sig _ valid signaturesRefineDependencies
    obtain ⟨_, sig⟩ := sig
    obtain ⟨⟨⟩, -⟩ := valid
  cases signaturesRefineDependencies with | @cons evenSig _ evenValid _ _ signaturesRefineDependencies =>
  obtain ⟨⟩ := signaturesRefineDependencies
  iterate 12
    cases dependenciesInhabitTheirSignatures
    rename_i dependency₁ dependency₂ _ _ wellTyped dependenciesInhabitTheirSignatures
    obtain ⟨_, dependency₁⟩ := dependency₁
    obtain ⟨_, dependency₂⟩ := dependency₂
    obtain ⟨⟨⟩, ⟨⟩, -⟩ := wellTyped
  cases dependenciesInhabitTheirSignatures with | @cons _ even₁ even₂ evenWellTyped _ _ _ dependenciesInhabitTheirSignatures =>
  obtain ⟨⟩ := dependenciesInhabitTheirSignatures
  obtain ⟨evenSigName, evenSig⟩ := evenSig
  obtain ⟨evenName₁, even₁⟩ := even₁; obtain ⟨evenName₂, even₂⟩ := even₂
  simp at evenValid; obtain ⟨⟨⟩, evenValid⟩ := evenValid
  cases evenSig with simp at evenValid | signature evenAbsent evenPresent =>
  obtain ⟨evenAbsentValid, evenPresentValid⟩ := evenValid
  cases evenAbsent with simp at evenAbsentValid | cons evenT evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | cons getIsEvenLaw evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | cons createEvenLaw evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | cons createOddLaw evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | nil =>
  obtain ⟨evenTValid, getIsEvenLawValid, createEvenLawValid, createOddLawValid⟩ :=
    evenAbsentValid
  cases evenT with simp at evenTValid | typeDecl evenT =>
  cases getIsEvenLaw with simp at getIsEvenLawValid | law getIsEvenLaw =>
  cases createEvenLaw with simp at createEvenLawValid | law createEvenLaw =>
  cases createOddLaw with simp at createOddLawValid | law createOddLaw =>
  obtain ⟨evenTParams, evenT⟩ := evenT
  cases evenTParams with simp at evenTValid | nil =>
  cases evenT with simp at evenTValid | abstract evenTLayout evenT =>
  obtain ⟨rfl, -⟩ := evenTValid
  obtain ⟨evenT, evenTRespectsLayout⟩ := evenT
  obtain ⟨getIsEvenFlag⟩ := getIsEvenLaw
  obtain ⟨createEvenFlag⟩ := createEvenLaw
  obtain ⟨createOddFlag⟩ := createOddLaw
  simp at getIsEvenLawValid createEvenLawValid createOddLawValid
  obtain ⟨⟨⟩, -⟩ := getIsEvenLawValid
  obtain ⟨⟨⟩, -⟩ := createEvenLawValid
  obtain ⟨⟨⟩, -⟩ := createOddLawValid
  simp at evenTRespectsLayout
  cases evenPresent with simp at evenPresentValid | cons evenCreate evenPresent =>
  cases evenPresent with simp at evenPresentValid | cons evenGet evenPresent =>
  cases evenPresent with simp at evenPresentValid | nil =>
  obtain ⟨evenCreateValid, -⟩ := evenPresentValid
  cases evenCreate with simp at evenCreateValid | val evenCreate =>
  cases evenCreate with (try simp at evenCreateValid) | object _ _ rest => (cases rest <;> simp at evenCreateValid) | arrow evenCreateDomain evenCreateCodomain =>
  cases evenCreateDomain with (try simp at evenCreateValid) | object _ _ rest => (cases rest <;> simp at evenCreateValid) | constr evenCreateDomain evenCreateDomainArgs =>
  cases evenCreateDomain with simp at evenCreateValid | predef evenCreateDomain =>
  cases evenCreateDomain with simp at evenCreateValid | int =>
  cases evenCreateDomainArgs with simp at evenCreateValid | nil =>
  cases evenCreateCodomain with (try simp at evenCreateValid) | object _ _ rest => (cases rest <;> simp at evenCreateValid) | constr evenCreateCodomain evenCreateCodomainArgs =>
  cases evenCreateCodomain with simp at evenCreateValid | predef evenCreateCodomain =>
  cases evenCreateCodomain with simp at evenCreateValid | option =>
  cases evenCreateCodomainArgs with simp at evenCreateValid | cons evenCreateCodomainArg evenCreateCodomainArgs =>
  cases evenCreateCodomainArgs with simp at evenCreateValid | nil =>
  cases evenCreateCodomainArg with (try simp at evenCreateValid) | object _ _ rest => (cases rest <;> simp at evenCreateValid) | constr evenCreateCodomainArg evenCreateCodomainArgArgs =>
  cases evenCreateCodomainArgArgs with simp at evenCreateValid | nil =>
  cases evenCreateCodomainArg with simp at evenCreateValid | inModule within index =>
  obtain ⟨⟨⟩, ⟨⟩⟩ := evenCreateValid
  simp at evenWellTyped; obtain ⟨⟨⟩, ⟨⟨⟩, evenWellTyped⟩⟩ := evenWellTyped
  obtain ⟨⟨⟨evenWellTyped, -, -⟩, -, -⟩, -, -⟩ := evenWellTyped
  cases evenWellTyped with | moduleRuntimeBlock evenWellTyped =>
  cases evenWellTyped with | cons createRelated _ =>
  cases createRelated with | closure createRelated =>
  cases createRelated with | extensionality threeRepresentable createRelated =>
  obtain ⟨threeOpt₁, threeOpt₂, createReduces₁, createReduces₂, threeOptsRelated⟩ :=
    createRelated (PER.Immediate.imm (bitsAboveLsb := 3))
  cases S.deterministic reduction₁
    (implementationReducesToBlock rfl _ createReduces₁
      (optionLayoutCanRepresentOption evenTRespectsLayout threeOptsRelated))
  cases S.deterministic reduction₂
    (implementationReducesToBlock rfl _ createReduces₂
      (optionLayoutCanRepresentOption evenTRespectsLayout
        (PER.symmetric _ threeOptsRelated)))
  simp
  exact .moduleRuntimeBlock (.cons threeOptsRelated .emptyList)

theorem implementationReducesToNone
    : Oxbow.Extracted.Downstream.implementation.mustReduceTo
        (.tagZeroImmutableBlock [.immediate ⟨0⟩])
        Oxbow.Extracted.Downstream.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies
    dependenciesInhabitTheirSignatures implementation
  subst context implementation
  iterate 12
    cases signaturesRefineDependencies
    rename_i sig _ valid signaturesRefineDependencies
    obtain ⟨_, sig⟩ := sig
    obtain ⟨⟨⟩, -⟩ := valid
  cases signaturesRefineDependencies with | @cons evenSig _ evenValid tailSig tailParametric signaturesRefineDependencies =>
  obtain ⟨⟩ := signaturesRefineDependencies
  iterate 12
    cases dependenciesInhabitTheirSignatures
    rename_i dependency _ wellTyped dependenciesInhabitTheirSignatures
    obtain ⟨_, dependency⟩ := dependency
    obtain ⟨⟨⟩, -⟩ := wellTyped
  cases dependenciesInhabitTheirSignatures with | @cons evenRelation even evenWellTyped tailRelations tailValues dependenciesInhabitTheirSignatures =>
  obtain ⟨⟩ := dependenciesInhabitTheirSignatures
  obtain ⟨evenSigName, evenSig⟩ := evenSig
  obtain ⟨evenName, even⟩ := even
  simp at evenValid; obtain ⟨⟨⟩, evenValid⟩ := evenValid
  cases evenSig with simp at evenValid | signature evenAbsent evenPresent =>
  obtain ⟨evenAbsentValid, evenPresentValid⟩ := evenValid
  cases evenAbsent with simp at evenAbsentValid | cons evenT evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | cons getIsEvenLaw evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | cons createEvenLaw evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | cons createOddLaw evenAbsent =>
  cases evenAbsent with simp at evenAbsentValid | nil =>
  obtain ⟨evenTValid, getIsEvenLawValid, createEvenLawValid, createOddLawValid⟩ :=
    evenAbsentValid
  cases evenT with simp at evenTValid | typeDecl evenT =>
  cases getIsEvenLaw with simp at getIsEvenLawValid | law getIsEvenLaw =>
  cases createEvenLaw with simp at createEvenLawValid | law createEvenLaw =>
  cases createOddLaw with simp at createOddLawValid | law createOddLaw =>
  obtain ⟨evenTParams, evenT⟩ := evenT
  cases evenTParams with simp at evenTValid | nil =>
  cases evenT with simp at evenTValid | abstract evenT =>
  cases evenPresent with simp at evenPresentValid | cons evenCreate evenPresent =>
  cases evenPresent with simp at evenPresentValid | cons evenGet evenPresent =>
  cases evenPresent with simp at evenPresentValid | nil =>
  obtain ⟨getIsEvenFlag⟩ := getIsEvenLaw
  obtain ⟨createEvenFlag⟩ := createEvenLaw
  obtain ⟨createOddFlag, createOddLayouts, createOddParams, createOddAssumptions, createOddConclusion⟩ := createOddLaw
  simp at getIsEvenLawValid createEvenLawValid createOddLawValid
  obtain ⟨⟨⟩, -⟩ := getIsEvenLawValid
  obtain ⟨⟨⟩, -⟩ := createEvenLawValid
  obtain ⟨⟨⟩, ⟨⟩, createOddParamsValid, createOddAssumptionsValid, createOddConclusionValid⟩ := createOddLawValid
  obtain ⟨createOddParam, rfl, createOddParamValid⟩ := createOddParamsValid
  obtain ⟨createOddAssumption, rfl, createOddAssumptionValid⟩ := createOddAssumptionsValid
  cases createOddParam with (try simp at createOddParamValid) | object _ _ rest => (cases rest <;> simp at createOddParamValid) | constr createOddParam createOddParamArgs =>
  cases createOddParam with simp at createOddParamValid | predef createOddParam =>
  cases createOddParam with simp at createOddParamValid | int =>
  cases createOddParamArgs with simp at createOddParamValid | nil =>
  cases createOddAssumption with simp at createOddAssumptionValid | comparesEqual createOddAssumptionType lhs rhs =>
  obtain ⟨createOddAssumptionTypeValid, rfl, rfl⟩ := createOddAssumptionValid
  cases createOddAssumptionType with (try simp at createOddAssumptionTypeValid) | object _ _ rest => (cases rest <;> simp at createOddAssumptionTypeValid) | constr createOddAssumptionType createOddAssumptionTypeArgs =>
  cases createOddAssumptionType with simp at createOddAssumptionTypeValid | predef createOddAssumptionType =>
  cases createOddAssumptionType with simp at createOddAssumptionTypeValid | int =>
  cases createOddAssumptionTypeArgs with simp at createOddAssumptionTypeValid | nil =>
  cases createOddConclusion with simp at createOddConclusionValid | comparesEqual createOddConclusionType lhs rhs =>
  obtain ⟨createOddConclusionTypeValid, rfl, rfl⟩ := createOddConclusionValid
  cases createOddConclusionType with (try simp at createOddConclusionTypeValid) | object _ _ rest => (cases rest <;> simp at createOddConclusionTypeValid) | constr createOddConclusionType createOddConclusionTypeArgs =>
  cases createOddConclusionType with simp at createOddConclusionTypeValid | predef createOddConclusionType =>
  cases createOddConclusionType with simp at createOddConclusionTypeValid | option =>
  cases createOddConclusionTypeArgs with simp at createOddConclusionTypeValid | cons createOddConclusionTypeArg createOddConclusionTypeArgs =>
  cases createOddConclusionTypeArgs with simp at createOddConclusionTypeValid | nil =>
  cases createOddConclusionTypeArg with (try simp at createOddConclusionTypeValid) | object _ _ rest => (cases rest <;> simp at createOddConclusionTypeValid) | constr createOddConclusionTypeArg createOddConclusionTypeArgArgs =>
  cases createOddConclusionTypeArg with simp at createOddConclusionTypeValid | inModule within index =>
  obtain ⟨⟨⟨⟩, ⟨⟩⟩, ⟨⟩⟩ := createOddConclusionTypeValid
  simp at evenWellTyped; obtain ⟨⟨⟩, evenWellTyped⟩ := evenWellTyped
  obtain ⟨⟨⟨evenWellTyped, createOdd, -⟩, -, -⟩, -, -⟩ := evenWellTyped
  cases evenWellTyped with | @moduleRuntimeBlock even _ evenWellTyped =>
  cases evenWellTyped with | @cons evenCreate _ _ even _ evenWellTyped =>
  cases evenWellTyped with | @cons evenGet _ _ even _ evenWellTyped =>
  cases evenWellTyped with | emptyList =>
  simp at createOdd
  obtain ⟨createThree, createThreeReduces, none, noneReduces, createThreeIsNone⟩ :=
    createOdd (.immediate ⟨3⟩) .imm .top .top
      (.immediate ⟨1⟩) (Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl)
      (.immediate ⟨1⟩) .alreadyReduced .imm
  cases S.deterministic noneReduces .alreadyReduced
  cases createThreeIsNone
  simp
  apply Reduce.step; apply S.letBinding; apply S.applyFunc; apply S.fieldValues; rfl
  apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps createThreeReduces) _)
  apply Reduce.step; apply S.letBindingValue (.value (.nonNull (.variantImmediate (by simp))))
  apply Reduce.step; apply S.makeBlock; rfl
  exact .alreadyReduced
