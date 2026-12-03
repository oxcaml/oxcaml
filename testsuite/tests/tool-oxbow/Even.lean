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

@[simp]
abbrev getIsEvenConclusion
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) [])
    (.apply
      (.apply
        (.function immediateLayout
          (.function immediateLayout
            (.scalarOperation
              (.binary
                .int
                (.integral (.modulo true .signed))
                (.var 1)
                (.var 0)))))
        (.apply (.var 1) (.var 0)))
      (.imm 2))
    (.imm 0)

@[simp]
abbrev createEvenAssumption
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) [])
    (.apply
      (.apply
        (.function immediateLayout
          (.function immediateLayout
            (.scalarOperation
              (.binary
                .int
                (.integral (.modulo true .signed))
                (.var 1)
                (.var 0)))))
        (.var 0))
      (.imm 2))
    (.imm 0)

@[simp]
abbrev createEvenConclusion
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) [])
    (.apply
      (.var 1)
      (.apply
        (.field (.compilationUnit "Stdlib__Option") 3)
        (.apply (.var 2) (.var 0))))
    (.var 0)

@[simp]
abbrev createOddAssumption
    {AbstractTypeConstructor
      : List TypeParameterLayout → TypeParameterLayout → Type}
    : LawClause (ValType AbstractTypeConstructor) :=
  .comparesEqual (.constr (.predef .int) [])
    (.apply
      (.apply
        (.function immediateLayout
          (.function immediateLayout
            (.scalarOperation
              (.binary
                .int
                (.integral (.modulo true .signed))
                (.var 1)
                (.var 0)))))
        (.var 0))
      (.imm 2))
    (.imm 1)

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
abbrev expectedRelation {Step} [S : StepRelation Step] : PER Value :=
  let reducesToTrue (e : Expr) : Prop := @Reduce Step e (.immediate ⟨1⟩)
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
          ( createOddAssumption
            |>.substitute i iRepresentable
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ) →
          ( createOddConclusion
            |>.substitute i iRepresentable
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ))
  |> PER.law
       (fun moduleBlockValues =>
          let moduleBlockValues : List ValueInLayout :=
            moduleBlockValues.map fun value =>
              { value, layout := .top, layoutCanRepresentValue := .top }
          ∀ i : Value,
          PER.immediate.eq i i →
          ∀ layout : Layout,
          (iRepresentable : layout.CanRepresent i) →
          ( createEvenAssumption
            |>.substitute i iRepresentable
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ) →
          ( createEvenConclusion
            |>.substitute i iRepresentable
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ))
  |> PER.law
       (fun moduleBlockValues =>
          let moduleBlockValues : List ValueInLayout :=
            moduleBlockValues.map fun value =>
              { value, layout := .top, layoutCanRepresentValue := .top }
          ∀ e : Value,
          evenImmediates.eq e e →
          ∀ layout : Layout,
          (eRepresentable : layout.CanRepresent e) →
          ( getIsEvenConclusion
            |>.substitute e eRepresentable
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ))

abbrev actualRelation {Step} [S : StepRelation Step] : PER Value :=
  @refinedInterface.structuralRelation! Step S []

example {Step} [S : StepRelation Step]
    : @actualRelation Step S = @expectedRelation Step S := by simp; rfl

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
  obtain ⟨⟩ := signaturesRefineDependencies
  obtain ⟨⟩ := dependenciesInhabitTheirSignatures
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
        (dependenciesInhabitTheirSignatures.ForAllPairs fun {a b c} related => by
          obtain ⟨_, _⟩ := a; obtain ⟨_, _⟩ := b; obtain ⟨_, _⟩ := c
          obtain ⟨namesAgree, -, related⟩ := related
          exact ⟨namesAgree, PER.transitive _ related (PER.symmetric _ related)⟩))
  obtain ⟨⟩ :=
    S.deterministic reduction₂
      (implementationReducesToValue signaturesRefineDependencies
        (dependenciesInhabitTheirSignatures.flip.ForAllPairs
          fun {a c b} related => by
            obtain ⟨_, _⟩ := a; obtain ⟨_, _⟩ := b; obtain ⟨_, _⟩ := c
            obtain ⟨namesAgree₀₁, namesAgree₁₂, related⟩ := related
            exact
              ⟨namesAgree₀₁.trans namesAgree₁₂,
                PER.transitive _ (PER.symmetric _ related) related⟩))
  obtain ⟨⟩ := signaturesRefineDependencies
  obtain ⟨⟩ := dependenciesInhabitTheirSignatures
  simp
  refine ⟨⟨⟨?_, ?_, ?_⟩, ?_, ?_⟩, ?_, ?_⟩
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
  · simp; intro i iIsInt _ _ iIsOdd
    cases iIsInt with | @imm i =>
    have iModTwoReducesToOne
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 1#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsOdd
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
      apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have odd : i.srem 2#63 = 1#63 := by
      split at iModTwoReducesToOne
      · assumption
      · simp at iModTwoReducesToOne
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [odd]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchValue; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.camlEqualImmediates; simp
    apply Reduce.alreadyReduced
  · simp; intro i iIsInt _ _ iIsOdd
    cases iIsInt with | @imm i =>
    have iModTwoReducesToOne
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 1#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsOdd
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
      apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have odd : i.srem 2#63 = 1#63 := by
      split at iModTwoReducesToOne
      · assumption
      · simp at iModTwoReducesToOne
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [odd]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchValue; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.camlEqualImmediates; simp
    apply Reduce.alreadyReduced
  · simp; intro i iIsInt _ _ iIsEven
    cases iIsInt with | @imm i =>
    have iModTwoReducesToZero
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 0#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsEven
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
      apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have even : i.srem 2#63 = 0#63 := by
      split at iModTwoReducesToZero
      · assumption
      · simp at iModTwoReducesToZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [even]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchValue; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.makeBlock; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg
    all_goals sorry
  · simp; intro i iIsInt _ _ iIsEven
    cases iIsInt with | @imm i =>
    have iModTwoReducesToZero
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 0#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsEven
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
      apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have even : i.srem 2#63 = 0#63 := by
      split at iModTwoReducesToZero
      · assumption
      · simp at iModTwoReducesToZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [even]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchValue; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.makeBlock; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg
    all_goals sorry
  · simp; intro e iIsEvenImm _ _
    cases iIsEvenImm with | @refinedImm i lsbIsZero =>
    have modTwoIsZero := modTwoZeroIfLsbZero lsbIsZero; simp at modTwoIsZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.camlEqualImmediates; simp [modTwoIsZero]
    apply Reduce.alreadyReduced
  · simp; intro e iIsEvenImm _ _
    cases iIsEvenImm with | @refinedImm i lsbIsZero =>
    have modTwoIsZero := modTwoZeroIfLsbZero lsbIsZero; simp at modTwoIsZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues (.value (.nonNull .immediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.binaryValues; rfl
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues (.value (.nonNull .generalValueImmediate)); simp
    apply Reduce.step; apply S.camlEqualImmediates; simp [modTwoIsZero]
    apply Reduce.alreadyReduced
