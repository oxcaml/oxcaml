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

def expectedValue (threeOpt : Value) : Value :=
  .tagZeroImmutableBlock [threeOpt]

theorem implementationReducesToValueIfEvenCreateDoes
    {Step : Expr → Expr → Prop} {evenCreateLayout : Layout} {evenCreateBody : Expr}
    (threeRepresentable : evenCreateLayout.CanRepresent (.immediate { bitsAboveLsb := 3 }))
    {restOfEven value}
    (evenCreateReduction
      : let evenCreate : Value := .closure evenCreateLayout evenCreateBody
        let even : Value := .tagZeroImmutableBlock (evenCreate :: restOfEven)
        Reduce Step
          (Oxbow.Extracted.Downstream.implementation.substituteCompilationUnits!
            [("Even", even)])
          value)
    : ∃ threeOpt,
        Reduce Step
          (evenCreateBody.substitute (.immediate { bitsAboveLsb := 3 }) threeRepresentable)
          threeOpt ∧
        value = .tagZeroImmutableBlock [threeOpt] := by
  sorry

theorem implementationReducesToValue
    : ∃ threeOpt,
      Oxbow.Extracted.Downstream.implementation.mustReduceTo
        (expectedValue threeOpt)
        Oxbow.Extracted.Downstream.dependencies := by
  refine ⟨sorry, ?_⟩ /- CR wsturgeon: replace with `constructor` -/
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
  obtain ⟨⟩ := evenTValid
  cases evenPresent with simp at evenPresentValid | cons evenCreate evenPresent =>
  cases evenPresent with simp at evenPresentValid | cons evenGet evenPresent =>
  cases evenPresent with simp at evenPresentValid | nil =>
  obtain ⟨evenCreateValid, evenGetValid⟩ := evenPresentValid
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
  cases evenCreateCodomainArg with simp at evenCreateValid | inModule within index =>
  obtain ⟨⟨⟨⟩, ⟨⟩⟩, ⟨⟩⟩ := evenCreateValid
  simp at evenWellTyped; obtain ⟨⟨⟩, evenWellTyped⟩ := evenWellTyped
  iterate 3 obtain ⟨evenWellTyped, -, -⟩ := evenWellTyped
  cases evenWellTyped with | @moduleRuntimeBlock even _ evenWellTyped =>
  cases evenWellTyped with | @cons evenCreate _ evenCreateWellTyped even _ evenWellTyped =>
  cases evenWellTyped with | @cons evenGet _ evenGetWellTyped even _ evenWellTyped =>
  cases evenWellTyped with | emptyList =>
  cases evenCreateWellTyped with | @closure _ evenCreate _ evenCreateWellTyped =>
  cases evenCreateWellTyped with | extensionality evenCreateRespectsLayout evenCreateWellTyped₁ =>
  simp at evenCreateWellTyped₁
  simp
  apply Reduce.step; apply S.letBinding; apply S.applyFunc; apply S.fieldValues; rfl
  apply Reduce.step; apply S.letBinding; apply S.applyValues
  exact evenCreateRespectsLayout .imm
  specialize @evenCreateWellTyped₁ (.immediate ⟨3#63⟩) (.immediate ⟨3#63⟩) (by constructor)
  apply Reduce.step; apply S.letBinding
  all_goals sorry /- CR-soon wsturgeon: use extensionality -/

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
  cases signaturesRefineDependencies with | @cons evenSig _ evenValid tailSig tailParametric signaturesRefineDependencies =>
  obtain ⟨⟩ := signaturesRefineDependencies
  iterate 12
    cases dependenciesInhabitTheirSignatures
    rename_i dependency₁ dependency₂ _ _ wellTyped dependenciesInhabitTheirSignatures
    obtain ⟨_, dependency₁⟩ := dependency₁
    obtain ⟨_, dependency₂⟩ := dependency₂
    obtain ⟨⟨⟩, ⟨⟩, -⟩ := wellTyped
  cases dependenciesInhabitTheirSignatures with | @cons evenRelation even₁ even₂ evenWellTyped tailRelations tailValues₁ tailValues₂ dependenciesInhabitTheirSignatures =>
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
  obtain ⟨evenTArity, evenT⟩ := evenT
  cases evenTArity with simp at evenTValid | zero =>
  cases evenT with simp at evenTValid | abstract evenT =>
  obtain ⟨⟩ := evenTValid
  cases evenPresent with simp at evenPresentValid | cons evenCreate evenPresent =>
  cases evenPresent with simp at evenPresentValid | cons evenGet evenPresent =>
  cases evenPresent with simp at evenPresentValid | nil =>
  obtain ⟨evenCreateValid, evenGetValid⟩ := evenPresentValid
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
  simp
  iterate 3 obtain ⟨evenWellTyped, -, -⟩ := evenWellTyped
  cases evenWellTyped with | moduleRuntimeBlock evenWellTyped =>
  cases evenWellTyped with | cons evenCreateWellTyped evenGetWellTyped =>
  cases evenCreateWellTyped with | closure evenCreateWellTyped =>
  cases evenCreateWellTyped with | extensionality _ evenCreateWellTyped =>
  cases evenGetWellTyped with | cons evenGetWellTyped empty =>
  cases empty with | emptyList =>
  simp at reduction₁
  cases reduction₁ with | step step₁ reduction₁ =>
  sorry /- CR-soon wsturgeon: after the above proof for reduction is finished -/
