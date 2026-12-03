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
      let ⟨_even_t_arity, even_t⟩ := even.getTypeConstructor! 0
      PER.moduleRuntimeBlock
        (PER.cons
          (PER.option (even_t.instantiatedWithArguments! []))
          PER.emptyList)

abbrev actualRelation {Step} [S : StepRelation Step] : PER Value :=
  Oxbow.Extracted.Downstream.dependencies.enforceModularityAndPartialEquivalence
    (fun refinedSignatures =>
      @refinedInterface.structuralRelation! Step S refinedSignatures.toContext!)

example {Step} [S : StepRelation Step]
    : @actualRelation Step S = @expectedRelation := by simp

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
  obtain ⟨evenTArity, evenT⟩ := evenT
  cases evenTArity with simp at evenTValid | zero =>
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

example
    : Oxbow.Extracted.Downstream.implementation.wellTyped
        refinedInterface
        Oxbow.Extracted.Downstream.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  obtain ⟨⟩ :=
    S.deterministic reduction₁
      (implementationReducesToNone signaturesRefineDependencies
        (dependenciesInhabitTheirSignatures.ForAllPairs fun {a b c} related => by
          obtain ⟨_, _⟩ := a; obtain ⟨_, _⟩ := b; obtain ⟨_, _⟩ := c
          obtain ⟨namesAgree, -, related⟩ := related
          exact ⟨namesAgree, PER.transitive _ related (PER.symmetric _ related)⟩))
  obtain ⟨⟩ :=
    S.deterministic reduction₂
      (implementationReducesToNone signaturesRefineDependencies
        (dependenciesInhabitTheirSignatures.flip.ForAllPairs
          fun {a c b} related => by
            obtain ⟨_, _⟩ := a; obtain ⟨_, _⟩ := b; obtain ⟨_, _⟩ := c
            obtain ⟨namesAgree₀₁, namesAgree₁₂, related⟩ := related
            exact
              ⟨namesAgree₀₁.trans namesAgree₁₂,
                PER.transitive _ (PER.symmetric _ related) related⟩))
  iterate 12
    cases signaturesRefineDependencies
    rename_i sig _ valid signaturesRefineDependencies
    obtain ⟨_, sig⟩ := sig
    obtain ⟨⟨⟩, -⟩ := valid
  cases signaturesRefineDependencies with | @cons evenSig _ evenValid _ _ signaturesRefineDependencies =>
  obtain ⟨⟩ := signaturesRefineDependencies
  obtain ⟨evenSigName, evenSig⟩ := evenSig
  simp at evenValid; obtain ⟨⟨⟩, evenValid⟩ := evenValid
  cases evenSig with simp at evenValid | signature evenAbsent evenPresent =>
  cases evenAbsent with simp at evenValid | cons evenT evenAbsent =>
  obtain ⟨⟨evenTValid, -⟩, -⟩ := evenValid
  cases evenT with simp at evenTValid | typeDecl evenT =>
  obtain ⟨evenTArity, evenT⟩ := evenT
  cases evenTArity with simp at evenTValid | zero =>
  cases evenT with simp at evenTValid | abstract evenT =>
  simp
  exact .moduleRuntimeBlock (.cons PER.OxCamlOption.none .emptyList)
