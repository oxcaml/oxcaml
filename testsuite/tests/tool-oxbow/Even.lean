import extracted_oxcaml_even
import Oxbow.SemanticTypes
open Oxbow.SemanticTypes
open Oxbow.Model
open Oxbow.Reduction

abbrev immediateLayout : Layout :=
  .value { nonNull := .immediate, nullability := .nonNull }

abbrev generalValueLayout : Layout :=
  .value { nonNull := .generalValue, nullability := .nonNull }

abbrev nullableGeneralValueLayout : Layout :=
  .value { nonNull := .generalValue, nullability := .nullable }

abbrev intModulo : Expr :=
  .function immediateLayout
    (.function immediateLayout
      (.scalarOperation
        (.binary .int (.integral (.modulo true .signed)) (.var 1) (.var 0))))

abbrev modTwo (dividend : Expr) : Expr :=
  .apply (.apply intModulo dividend) (.imm 2)

abbrev getOfOptionGetOfCreate : Expr :=
  .apply
    (.var 1)
    (.apply
      (.field (.compilationUnit "Stdlib__Option") 3)
      (.apply (.var 2) (.var 0)))

@[simp]
abbrev getIsEvenConclusion
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) [])
    (modTwo (.apply (.var 1) (.var 0)))
    (.imm 0)

@[simp]
abbrev createEvenAssumption
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) []) (modTwo (.var 0)) (.imm 0)

@[simp]
abbrev createEvenConclusion
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) []) getOfOptionGetOfCreate (.var 0)

@[simp]
abbrev createOddAssumption
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) []) (modTwo (.var 0)) (.imm 1)

@[simp]
abbrev createOddConclusion
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual
    (.constr (.predef .option) [.constr (.inModule (.inContext 0) 0) []])
    (.apply (.var 2) (.var 0))
    (.imm 0)

@[simp]
abbrev expectedInterface : ModuleType Parametric :=
  let int : ValType Parametric := .constr (.predef .int) []
  let t : ValType Parametric := .constr (.inModule (.inContext 0) 0) []
  let t_option : ValType Parametric := .constr (.predef .option) [t]
  let create : ValType Parametric := .arrow int t_option
  let get : ValType Parametric := .arrow t int

  .signature
    (absent :=
      [ .typeDecl { params := [], manifest := .abstract .generalValue .parametric }
      , .law
          { flag := .provable
          , typeParameterLayouts := []
          , params := [.constr (.inModule (.inContext 0) 0) []]
          , assumptions := []
          , conclusion := getIsEvenConclusion
          }
      , .law
          { flag := .provable
          , typeParameterLayouts := []
          , params := [.constr (.predef .int) []]
          , assumptions := [createEvenAssumption]
          , conclusion := createEvenConclusion
          }
      , .law
          { flag := .provable
          , typeParameterLayouts := []
          , params := [.constr (.predef .int) []]
          , assumptions := [createOddAssumption]
          , conclusion := createOddConclusion
          }
      ])
    (present := [.val create, .val get])

abbrev expectedImplementation : Expr :=
  let get : Expr := .function nullableGeneralValueLayout (Expr.var 0)
  let intMod : BinaryScalarOperation := .integral (.modulo true .signed)
  let immZero : Immediate := { bitsAboveLsb := 0 }
  let argModTwo : Expr := .scalarOperation (.binary .int intMod (.var 0) (.imm 2))
  let argIsEven : Expr :=
    .apply (.apply (.primitive .physicalEquality) argModTwo) (.imm 0)
  let bodyIfFalse : ImmediateSwitchCase :=
    { immediate := immZero, body := .imm 0 }
  let bodyIfTrue : Expr := .apply (.primitive (.makeBlock .immutable 1 0)) (.var 0)
  let create : Expr :=
    .function immediateLayout
      (.switch argIsEven 2 0 [bodyIfFalse] [] (.some bodyIfTrue))

  .letBinding generalValueLayout get
    (.letBinding generalValueLayout create
      (.apply
        (.apply
          (.primitive (.makeBlock .immutable 2 0))
          (.var 0))
        (.var 1)))

abbrev expectedDependencies : List (String × ModuleType Parametric) :=
  [ ( "CamlinternalFormatBasics"
    , Oxbow.Extracted.CamlinternalFormatBasics.interface )
  , ( "Stdlib"
    , Oxbow.Extracted.Stdlib.interface), ("Stdlib__Either", Oxbow.Extracted.Stdlib__Either.interface )
  , ( "Stdlib__Sys"
    , Oxbow.Extracted.Stdlib__Sys.interface), ("Stdlib__Int32", Oxbow.Extracted.Stdlib__Int32.interface )
  , ( "Stdlib__Int64"
    , Oxbow.Extracted.Stdlib__Int64.interface), ("Stdlib__Obj", Oxbow.Extracted.Stdlib__Obj.interface )
  , ( "CamlinternalLazy"
    , Oxbow.Extracted.CamlinternalLazy.interface )
  , ( "Stdlib__Atomic"
    , Oxbow.Extracted.Stdlib__Atomic.interface )
  , ( "Stdlib__Lazy"
    , Oxbow.Extracted.Stdlib__Lazy.interface), ("Stdlib__Seq", Oxbow.Extracted.Stdlib__Seq.interface )
  , ( "Stdlib__Option"
    , Oxbow.Extracted.Stdlib__Option.interface)
  ]

example : Oxbow.Extracted.Even.dependencies = expectedDependencies := by rfl
example : Oxbow.Extracted.Even.interface = expectedInterface := by rfl
example : Oxbow.Extracted.Even.implementation = expectedImplementation := by rfl

def evenImmediates : PER Value :=
  PER.refinedImmediate (fun bits : BitVec 63 => bits[0] = false)

theorem evenImmediates.respectsLayout
    : evenImmediates.RespectsParameterLayout .generalValue := by
  rintro _ _ ⟨⟩; exact .value (.nonNull .generalValueImmediate)

abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  let int : ValType _ := .constr (.predef .int) []
  let t : ValType _ := .constr (.inModule (.inContext 0) 0) []
  let t_option : ValType _ := .constr (.predef .option) [t]
  let create : ValType _ := .arrow int t_option
  let get : ValType _ := .arrow t int

  .signature
    (absent :=
      [ .typeDecl
          { params := []
          , manifest :=
              .abstract .generalValue
                ⟨evenImmediates, evenImmediates.respectsLayout⟩
          }
      , .law
          { flag := .provable
          , typeParameterLayouts := []
          , params := [.constr (.inModule (.inContext 0) 0) []]
          , assumptions := []
          , conclusion := getIsEvenConclusion
          }
      , .law
          { flag := .provable
          , typeParameterLayouts := []
          , params := [.constr (.predef .int) []]
          , assumptions := [createEvenAssumption]
          , conclusion := createEvenConclusion
          }
      , .law
          { flag := .provable
          , typeParameterLayouts := []
          , params := [.constr (.predef .int) []]
          , assumptions := [createOddAssumption]
          , conclusion := createOddConclusion
          }
      ])
    (present := [.val create, .val get])

example
    : refinedInterface.validWrtExtraction
        Oxbow.Extracted.Even.interface := by simp

@[simp]
abbrev expectedRelation {Step} [S : StepRelation Step]
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    : PER Value :=
  PER.moduleRuntimeBlock
    (PER.cons
      (@PER.closure Step S PER.immediate (PER.option evenImmediates))
      (PER.cons
        (@PER.closure Step S evenImmediates PER.immediate)
        PER.emptyList))
  |> PER.law
       (fun moduleBlockValues =>
          let moduleBlockValues : List ValueInLayout :=
            moduleBlockValues.map fun value =>
              { value, layout := .top, layoutCanRepresentValue := .top }
          ∀ i : Value,
          PER.immediate.eq i i →
          ∀ layout : Layout,
          (iRepresentable : layout.CanRepresent i) →
          ∀ dependencyValues₁ dependencyValues₂ : List (String × Value),
          @dependencies.DependencyValuesRelated Step S
            dependencyValues₁ dependencyValues₂ →
          let side (dependencyValues : List (String × Value)) (expr : Expr) :=
            expr.substitute i iRepresentable
            |>.substituteAll moduleBlockValues
            |>.substituteCompilationUnits! dependencyValues
          PER.immediate.RelatesExpressionsAfterReduction Step
            (side dependencyValues₁ (modTwo (.var 0)))
            (side dependencyValues₂ (.imm 1)) →
          (PER.option evenImmediates).RelatesExpressionsAfterReduction Step
            (side dependencyValues₁ (.apply (.var 2) (.var 0)))
            (side dependencyValues₂ (.imm 0)))
  |> PER.law
       (fun moduleBlockValues =>
          let moduleBlockValues : List ValueInLayout :=
            moduleBlockValues.map fun value =>
              { value, layout := .top, layoutCanRepresentValue := .top }
          ∀ i : Value,
          PER.immediate.eq i i →
          ∀ layout : Layout,
          (iRepresentable : layout.CanRepresent i) →
          ∀ dependencyValues₁ dependencyValues₂ : List (String × Value),
          @dependencies.DependencyValuesRelated Step S
            dependencyValues₁ dependencyValues₂ →
          let side (dependencyValues : List (String × Value)) (expr : Expr) :=
            expr.substitute i iRepresentable
            |>.substituteAll moduleBlockValues
            |>.substituteCompilationUnits! dependencyValues
          PER.immediate.RelatesExpressionsAfterReduction Step
            (side dependencyValues₁ (modTwo (.var 0)))
            (side dependencyValues₂ (.imm 0)) →
          PER.immediate.RelatesExpressionsAfterReduction Step
            (side dependencyValues₁ getOfOptionGetOfCreate)
            (side dependencyValues₂ (.var 0)))
  |> PER.law
       (fun moduleBlockValues =>
          let moduleBlockValues : List ValueInLayout :=
            moduleBlockValues.map fun value =>
              { value, layout := .top, layoutCanRepresentValue := .top }
          ∀ e : Value,
          evenImmediates.eq e e →
          ∀ layout : Layout,
          (eRepresentable : layout.CanRepresent e) →
          ∀ dependencyValues₁ dependencyValues₂ : List (String × Value),
          @dependencies.DependencyValuesRelated Step S
            dependencyValues₁ dependencyValues₂ →
          let side (dependencyValues : List (String × Value)) (expr : Expr) :=
            expr.substitute e eRepresentable
            |>.substituteAll moduleBlockValues
            |>.substituteCompilationUnits! dependencyValues
          PER.immediate.RelatesExpressionsAfterReduction Step
            (side dependencyValues₁ (modTwo (.apply (.var 1) (.var 0))))
            (side dependencyValues₂ (.imm 0)))

abbrev actualRelation {Step} [S : StepRelation Step]
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    : PER Value :=
  @refinedInterface.structuralRelation! Step S dependencies

example {Step} [S : StepRelation Step]
    (dependencies : List (String × ModuleType SemanticTypeConstructor))
    : @actualRelation Step S dependencies = @expectedRelation Step S dependencies := by
  simp; rfl

@[simp]
abbrev expectedValue : Value :=
  .tagZeroImmutableBlock
    [ .closure immediateLayout
        (.switch
          (.apply
            (.apply
              (.primitive .physicalEquality)
              (.scalarOperation
                (.binary .int (.integral (.modulo true .signed)) (.var 0) (.imm 2))))
            (.imm 0))
          2 0
          [{ immediate := { bitsAboveLsb := 0 }, body := .imm 0 }]
          []
          (.some (.apply (.primitive (.makeBlock .immutable 1 0)) (.var 0)))),
      .closure nullableGeneralValueLayout (.var 0) ]

theorem implementationReducesToValue
    : Oxbow.Extracted.Even.implementation.mustReduceTo
        expectedValue
        Oxbow.Extracted.Even.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context
    dependencies dependenciesInhabitTheirSignatures implementation
  subst context implementation
  exact Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl

theorem lsbZeroIfModTwoZero {bits : BitVec 63} (remainderZero : bits.srem 2 = 0)
    : bits[0] = false := by
  have remainderZero := congrArg BitVec.toNat remainderZero
  simp [BitVec.srem, BitVec.msb_eq_decide] at remainderZero
  have := bits.isLt
  split at remainderZero <;> simp_all [BitVec.toNat_umod, BitVec.toNat_neg,
    BitVec.getElem_eq_testBit_toNat, Nat.testBit_zero] <;> omega

theorem modTwoZeroIfLsbZero {bits : BitVec 63} (lsbZero : bits[0] = false)
    : bits.srem 2 = 0 := by
  apply BitVec.eq_of_toNat_eq
  simp [BitVec.srem, BitVec.msb_eq_decide]
  have := bits.isLt
  simp [BitVec.getElem_eq_testBit_toNat, Nat.testBit_zero] at lsbZero
  split <;> simp_all [BitVec.toNat_umod, BitVec.toNat_neg] <;> omega

theorem ifInputRelationIsEqualityThenDiagonalSufficesForExtensionality
    {Step : Expr → Expr → Prop} [S : StepRelation Step]
    {layout : Layout} {domain codomain : PER Value} {body : Expr}
    (domainRespectsLayout : domain.RespectsLayout layout)
    (domainIsEquality : ∀ {lhs rhs}, domain.eq lhs rhs → lhs = rhs)
    (totalAndRelated :
      ∀ {input} (inDomain : domain.eq input input),
      ∃ output,
        Reduce Step (body.substitute input (domainRespectsLayout inDomain)) output ∧
        codomain.eq output output)
    : (@PER.extensionality Step S layout domain codomain).eq body body := by
  refine .extensionality domainRespectsLayout fun {input₁ input₂} inputsRelated => ?_
  cases domainIsEquality inputsRelated
  obtain ⟨output, reduction, related⟩ := totalAndRelated inputsRelated
  exact ⟨output, output, reduction, reduction, related⟩

example
    : Oxbow.Extracted.Even.implementation.wellTyped
        refinedInterface
        Oxbow.Extracted.Even.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  obtain ⟨⟩ :=
    S.deterministic reduction₁
      (implementationReducesToValue signaturesRefineDependencies
        dependenciesInhabitTheirSignatures.left)
  obtain ⟨⟩ :=
    S.deterministic reduction₂
      (implementationReducesToValue signaturesRefineDependencies
        dependenciesInhabitTheirSignatures.right)
  iterate 11
    cases signaturesRefineDependencies
    rename_i sig _ valid signaturesRefineDependencies
    obtain ⟨_, sig⟩ := sig
    obtain ⟨⟨⟩, -⟩ := valid
  cases signaturesRefineDependencies with
  | @cons optionSig _ optionValid _ _ signaturesRefineDependencies =>
  obtain ⟨⟩ := signaturesRefineDependencies
  obtain ⟨optionName, optionSig⟩ := optionSig
  simp at optionValid; obtain ⟨⟨⟩, optionValid⟩ := optionValid
  clear dependenciesInhabitTheirSignatures
  simp
  refine ⟨⟨⟨?block, ?createOdd, ?createOdd⟩, ?createEven, ?createEven⟩, ?getIsEven, ?getIsEven⟩
  case block =>
    · constructor
      constructor
      · constructor
        apply ifInputRelationIsEqualityThenDiagonalSufficesForExtensionality
          fun related => by cases related; exact .value (.nonNull .immediate)
        · rintro _ _ ⟨⟩; rfl
        · rintro _ ⟨⟩
          rename_i bits
          by_cases even : bits.srem 2#63 = 0#63
          · refine
              ⟨.tagZeroImmutableBlock [.immediate { bitsAboveLsb := bits }],
                ?_,
                PER.OxCamlOption.some
                  (PER.RefinedImmediate.refinedImm (lsbZeroIfModTwoZero even))⟩
            simp
            apply Reduce.step; apply S.switchScrutinee
            apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
            apply Reduce.step; apply S.switchScrutinee
            apply S.physicalEqualityImmediates
            rw [if_pos even]
            apply Reduce.step; apply S.switchValue; rfl
            apply Reduce.step; apply S.makeBlock; rfl
            apply Reduce.alreadyReduced
          · refine ⟨.immediate { bitsAboveLsb := 0 }, ?_, PER.OxCamlOption.none⟩
            simp
            apply Reduce.step; apply S.switchScrutinee
            apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
            apply Reduce.step; apply S.switchScrutinee
            apply S.physicalEqualityImmediates
            rw [if_neg even]
            apply Reduce.step; apply S.switchValue; rfl
            apply Reduce.alreadyReduced
      · constructor
        · constructor
          apply ifInputRelationIsEqualityThenDiagonalSufficesForExtensionality
            fun related => by cases related; exact .value (.nonNull .generalValueImmediate)
          · rintro _ _ ⟨⟩; rfl
          · rintro _ ⟨⟩
            exact ⟨_, by simp; exact .alreadyReduced, PER.Immediate.imm⟩
        · constructor
  case createOdd =>
    intro param paramIsInt layout paramRepresentable dependencyValues₁
      dependencyValues₂ _ remainder reducesToRemainder one reducesToOne
      remainderIsOne
    cases paramIsInt with | @imm i =>
    obtain ⟨⟩ := Reduce.bindWithFuel reducesToRemainder (f := some) (fuel := 10) rfl
    obtain ⟨⟩ := Reduce.bindWithFuel reducesToOne (f := some) (fuel := 10) rfl
    generalize odd : i.srem 2#63 = remainder at remainderIsOne
    cases remainderIsOne
    refine
      ⟨.immediate ⟨0⟩, .immediate ⟨0⟩, ?_,
        Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl,
        .none⟩
    apply Reduce.step (S.applyValues (.value (.nonNull .immediate)))
    apply Reduce.afterSteps
      (Steps.switchScrutinee
        (Reduce.toSteps
          (Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10)
            (v := .immediate ⟨if i.srem 2#63 = 0#63 then 1#63 else 0#63⟩)
            rfl)))
    simp only [odd]
    exact Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl
  case createEven =>
    intro param paramIsInt layout paramRepresentable dependencyValues₁
      dependencyValues₂ dependencyValuesRelated remainder reducesToRemainder zero
      reducesToZero remainderIsZero
    cases paramIsInt with | @imm i =>
    obtain ⟨⟩ := Reduce.bindWithFuel reducesToRemainder (f := some) (fuel := 10) rfl
    obtain ⟨⟩ := Reduce.bindWithFuel reducesToZero (f := some) (fuel := 10) rfl
    generalize even : i.srem 2#63 = remainder at remainderIsZero
    cases remainderIsZero
    obtain ⟨option₁, tail₁, option₂, tail₂, rfl, rfl, optionsRelated, tailsRelated⟩ :=
      dependencyValuesRelated.cons
    cases optionSig with
    | functor _ _ => simp at optionValid
    | signature optionAbsent optionPresent =>
    obtain ⟨fields₁, fields₂, rfl, rfl, length₁, -⟩ :=
      ModuleType.structuralRelationInScope!.moduleBlock optionsRelated
    simp at optionValid
    obtain ⟨optionAbsentValid, optionPresentValid⟩ := optionValid
    have optionPresentLength := congrArg List.length optionPresentValid
    simp at optionPresentLength
    rw [optionPresentLength] at length₁
    obtain ⟨f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, rfl⟩ : ∃ f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15, fields₁ = [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15] :=
      match fields₁, length₁ with
      | [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15], _ => ⟨f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, rfl⟩
    cases optionAbsent with simp at optionAbsentValid | cons optionT optionAbsent =>
    cases optionAbsent with simp at optionAbsentValid | cons getSome optionAbsent =>
    cases optionAbsent with simp at optionAbsentValid | nil =>
    obtain ⟨optionTValid, getSomeValid⟩ := optionAbsentValid
    cases optionT with simp at optionTValid | typeDecl optionT =>
    cases getSome with simp at getSomeValid | law getSome =>
    obtain ⟨getSomeFlag, getSomeLayouts, getSomeParams, getSomeAssumptions, getSomeConclusion⟩ := getSome
    simp at getSomeValid
    obtain ⟨rfl, rfl, ⟨getSomeParam, rfl, getSomeParamValid⟩, rfl, getSomeConclusionValid⟩ :=
      getSomeValid
    cases getSomeParam with (try simp at getSomeParamValid) | object _ _ rest => (cases rest <;> simp at getSomeParamValid) | var deBruijn =>
    cases getSomeParamValid
    cases getSomeConclusion with simp at getSomeConclusionValid | comparesEqual getSomeType lhs rhs =>
    obtain ⟨getSomeTypeValid, rfl, rfl⟩ := getSomeConclusionValid
    cases getSomeType with (try simp at getSomeTypeValid) | object _ _ rest => (cases rest <;> simp at getSomeTypeValid) | var deBruijn =>
    cases getSomeTypeValid
    rw [ModuleType.structuralRelationInScope!] at optionsRelated
    simp only [List.foldr, ModuleItemAbsentAtRuntime.structuralRelationInScope!] at optionsRelated
    obtain ⟨-, getSomeHolds, -⟩ := optionsRelated
    simp only [LawDecl.structuralRelationInScope!] at getSomeHolds
    let typeVariables
        : (deBruijn : Nat) →
          PER.InLayout
            ([TypeParameterLayout.generalValue][deBruijn]?.getD .layoutPolymorphic)
      | 0 => ⟨PER.immediate, by rintro _ _ ⟨⟩; exact .value (.nonNull .generalValueImmediate)⟩
      | _ + 1 => .never
    have getSome := getSomeHolds typeVariables
    simp only [LawDecl.toProp!, List.toProp!, LawClause.structuralRelationInScope!,
      ValType.structuralRelationInScope!, GenericOverFunctorParameters.ValType.toOpenType,
      List.map, List.foldr] at getSome
    have getSomeAtI := getSome (.immediate ⟨i⟩) .imm .top .top tail₁ tail₂ tailsRelated
    simp only [LawClause.mapExprs, LawClause.mapSides, LawClause.toProp] at getSomeAtI
    obtain ⟨getResult, i', getReduces, iReduces, getResultIsI⟩ := getSomeAtI
    simp only [Expr.substituteAll, List.foldr, Expr.substitute, Expr.substituteExpr,
      Expr.substituteCompilationUnits!, List.length_nil] at iReduces getReduces
    simp only [Nat.lt_irrefl, Nat.not_lt_zero, ↓reduceIte, Nat.reduceSub, Nat.reduceEqDiff,
      Expr.substituteExpr, Expr.substituteCompilationUnits!] at iReduces getReduces
    cases S.deterministic iReduces .alreadyReduced
    cases getResultIsI
    have getOfSome := S.strip getReduces (S.applyArg (S.makeBlock rfl))
    refine
      ⟨.immediate ⟨i⟩, .immediate ⟨i⟩, ?_,
        Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl,
        .imm⟩
    apply Reduce.afterSteps
      (Steps.applyArg
        (Steps.applyArg
          (Reduce.toSteps (v := .tagZeroImmutableBlock [.immediate ⟨i⟩]) ?createReduces)))
    · apply Reduce.step (S.applyArg (S.applyFunc (S.fieldValues rfl)))
      apply Reduce.afterSteps (Steps.applyArg (Reduce.toSteps getOfSome))
      exact Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl
    · apply Reduce.step (S.applyValues (.value (.nonNull .immediate)))
      apply Reduce.afterSteps
        (Steps.switchScrutinee
          (Reduce.toSteps
            (Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10)
              (v := .immediate ⟨if i.srem 2#63 = 0#63 then 1#63 else 0#63⟩)
              rfl)))
      simp only [even]
      exact Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl
  case getIsEven =>
    intro e eIsEven layout eRepresentable dependencyValues₁ dependencyValues₂ _
    cases eIsEven with | @refinedImm i lsbIsZero =>
    refine
      ⟨.immediate ⟨i.srem 2#63⟩, .immediate ⟨0⟩,
        Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl,
        Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl,
        ?_⟩
    rw [show i.srem 2#63 = 0 from modTwoZeroIfLsbZero lsbIsZero]
    exact .imm
