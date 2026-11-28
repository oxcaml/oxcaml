import extracted_oxcaml_even
import Oxbow.SemanticTypes
open Oxbow.SemanticTypes
open Oxbow.Model
open Oxbow.Reduction

@[simp]
abbrev getIsEvenConclusion : Expr :=
  .apply
    (.apply
      (.function
        (.function
          (.apply
            (.apply
              (.primitive (.cCall "caml_equal"))
              (.var 1))
            (.var 0))))
      (.apply
        (.apply
          (.function
            (.function
              (.scalarOperation
                (.binary
                  .int
                  (.integral (.modulo true .signed))
                  (.var 1)
                  (.var 0)))))
          (.apply (.var 1) (.var 0)))
        (.val (.immediate ⟨2⟩))))
    (.val (.immediate ⟨0⟩))

@[simp]
abbrev createEvenAssumption : Expr :=
  .apply
    (.apply
      (.function
        (.function
          (.apply
            (.apply (.primitive (.cCall "caml_equal")) (.var 1))
            (.var 0))))
      (.apply
        (.apply
          (.function
            (.function
              (.scalarOperation
                (.binary
                  .int
                  (.integral (.modulo true .signed))
                  (.var 1)
                  (.var 0)))))
          (.var 0))
        (.val (.immediate ⟨2⟩))))
    (.val (.immediate ⟨0⟩))

@[simp]
abbrev createEvenConclusion : Expr :=
  .apply
    (.apply
      (.function
        (.function
          (.apply
            (.apply (.primitive (.cCall "caml_equal")) (.var 1))
            (.var 0))))
      (.apply
        (.var 1)
        (.apply
          (.field (.compilationUnit "Stdlib__Option") 3)
          (.apply (.var 2) (.var 0)))))
    (.var 0)

@[simp]
abbrev createOddAssumption : Expr :=
  .apply
    (.apply
      (.function
        (.function
          (.apply
            (.apply (.primitive (.cCall "caml_equal")) (.var 1))
            (.var 0))))
      (.apply
        (.apply
          (.function
            (.function
              (.scalarOperation
                (.binary
                  .int
                  (.integral (.modulo true .signed))
                  (.var 1)
                  (.var 0)))))
          (.var 0))
        (.val (.immediate ⟨2⟩))))
    (.val (.immediate ⟨1⟩))

@[simp]
abbrev createOddConclusion : Expr :=
  .apply
    (.apply
      (.function
        (.function
          (.apply
            (.apply (.primitive (.cCall "caml_equal")) (.var 1))
            (.var 0))))
      (.apply (.var 2) (.var 0)))
    (.val (.immediate ⟨0⟩))

@[simp]
abbrev expectedInterface : ModuleType Parametric :=
  let int : ValType Parametric := .constr (.predef .int) []
  let t : ValType Parametric := .constr (.inModule (.inContext 0) 0) []
  let t_option : ValType Parametric := .constr (.predef .option) [t]
  let create : ValType Parametric := .arrow int t_option
  let get : ValType Parametric := .arrow t int

  .signature
    (absent :=
      [ .typeDecl { manifest := .abstract .parametric, arity := 0 }
      , .law
          { params := [.constr (.inModule (.inContext 0) 0) []]
          , assumptions := []
          , conclusion := getIsEvenConclusion
          }
      , .law
          { params := [.constr (.predef .int) []]
          , assumptions := [createEvenAssumption]
          , conclusion := createEvenConclusion
          }
      , .law
          { params := [.constr (.predef .int) []]
          , assumptions := [createOddAssumption]
          , conclusion := createOddConclusion
          }
      ])
    (present := [.val create, .val get])

abbrev expectedImplementation : Expr :=
  let get : Expr := .function (Expr.var 0)
  let intMod : BinaryScalarOperation := .integral (.modulo true .signed)
  let immZero : Immediate := { bitsAboveLsb := 0 }
  let immOne : Immediate := { bitsAboveLsb := 1 }
  let immTwo : Immediate := { bitsAboveLsb := 2 }
  let zero : Expr := .val (.immediate immZero)
  let two : Expr := .val (.immediate immTwo)
  let argModTwo : Expr := .scalarOperation (.binary .int intMod (.var 0) two)
  let argIsEven : Expr :=
    .apply (.apply (.primitive .physicalEquality) argModTwo) zero
  let bodyIfFalse : ImmediateSwitchCase :=
    { immediate := immZero, body := zero }
  let bodyIfTrue : ImmediateSwitchCase :=
    { immediate := immOne
    , body := .apply (.primitive (.makeBlock .immutable 1 0)) (.var 0) }
  let create : Expr :=
    .function (.switch argIsEven 2 0 [bodyIfFalse, bodyIfTrue] [] none)

  .letBinding get
    (.letBinding create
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

abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  let int : ValType _ := .constr (.predef .int) []
  let t : ValType _ := .constr (.inModule (.inContext 0) 0) []
  let t_option : ValType _ := .constr (.predef .option) [t]
  let create : ValType _ := .arrow int t_option
  let get : ValType _ := .arrow t int

  .signature
    (absent :=
      [ .typeDecl { manifest := .abstract evenImmediates, arity := 0 }
      , .law
          { params := [.constr (.inModule (.inContext 0) 0) []]
          , assumptions := []
          , conclusion := getIsEvenConclusion
          }
      , .law
          { params := [.constr (.predef .int) []]
          , assumptions := [createEvenAssumption]
          , conclusion := createEvenConclusion
          }
      , .law
          { params := [.constr (.predef .int) []]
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
          ∀ i : Value,
          PER.immediate.eq i i →
          ( createOddAssumption
            |>.substitute i
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ) →
          ( createOddConclusion
            |>.substitute i
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ))
  |> PER.law
       (fun moduleBlockValues =>
          ∀ i : Value,
          PER.immediate.eq i i →
          ( createEvenAssumption
            |>.substitute i
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ) →
          ( createEvenConclusion
            |>.substitute i
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ))
  |> PER.law
       (fun moduleBlockValues =>
          ∀ e : Value,
          evenImmediates.eq e e →
          ( getIsEvenConclusion
            |>.substitute e
            |>.substituteAll moduleBlockValues
            |> reducesToTrue ))

abbrev actualRelation {Step} [S : StepRelation Step] : PER Value :=
  @refinedInterface.structuralRelation! Step S []

example {Step} [S : StepRelation Step]
    : @actualRelation Step S = @expectedRelation Step S := by simp; rfl

@[simp]
abbrev expectedValue : Value :=
  .indirection
    (.noMutableFields
      { tag := 0,
        contents :=
          .values
            [.indirection
                (.noMutableFields
                  { tag := 247,
                    contents :=
                      .closure
                        (.switch
                          (.apply
                            (.apply
                              (.primitive .physicalEquality)
                              (.scalarOperation
                                (.binary .int
                                  (.integral (.modulo true .signed))
                                  (.var 0)
                                  (.val (.immediate { bitsAboveLsb := 2 })))))
                            (.val (.immediate { bitsAboveLsb := 0 })))
                          2 0
                          [ { immediate := { bitsAboveLsb := 0 },
                              body :=
                                .val
                                  (.immediate { bitsAboveLsb := 0 }) },
                            { immediate := { bitsAboveLsb := 1 },
                              body :=
                                .apply
                                  (.primitive (.makeBlock .immutable 1 0))
                                  (.var 0) } ]
                          [] none) }),
              .indirection
                (.noMutableFields
                  { tag := 247,
                    contents := .closure (.var 0) })] })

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
  simp
  apply Reduce.step; apply S.letBinding; apply S.function
  apply Reduce.step; apply S.letBindingValue; simp
  apply Reduce.step; apply S.letBinding; apply S.function
  apply Reduce.step; apply S.letBindingValue; simp
  apply Reduce.step; apply S.makeBlock; rfl
  apply Reduce.alreadyReduced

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

theorem ifInputRelationIsEqualityThenDiagonalSufficesForExtensionality {Step}
    {domain codomain : PER Value} {body : Expr}
    (domainIsEquality : ∀ {lhs rhs}, domain.eq lhs rhs → lhs = rhs)
    (resultsRelated :
      ∀ {input output}, domain.eq input input →
      Reduce Step (body.substitute input) output →
      codomain.eq output output)
    : (PER.extensionality domain codomain).eq
        (fun input output => Reduce Step (body.substitute input) output)
        (fun input output => Reduce Step (body.substitute input) output) := by
  have atLeastAsDefined
      : PER.atLeastAsDefinedAs domain codomain
          (fun input output => Reduce Step (body.substitute input) output)
          (fun input output => Reduce Step (body.substitute input) output) := by
    intro lhs rhs inputsRelated output reduction
    cases domainIsEquality inputsRelated
    exact ⟨output, reduction, resultsRelated inputsRelated reduction⟩
  exact .extensionality atLeastAsDefined atLeastAsDefined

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
        (dependenciesInhabitTheirSignatures.forAllPairs fun {a b c} related => by
          obtain ⟨_, _⟩ := a; obtain ⟨_, _⟩ := b; obtain ⟨_, _⟩ := c
          obtain ⟨namesAgree, -, related⟩ := related
          exact ⟨namesAgree, PER.transitive _ related (PER.symmetric _ related)⟩))
  obtain ⟨⟩ :=
    S.deterministic reduction₂
      (implementationReducesToValue signaturesRefineDependencies
        (dependenciesInhabitTheirSignatures.flip.forAllPairs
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
      · rintro _ _ ⟨⟩; rfl
      · rintro _ output ⟨⟩ reduction
        rename_i bits
        by_cases even : bits.srem 2#63 = 0#63
        · obtain ⟨⟩ := S.deterministic reduction
            (v' :=
              .indirection
                (.noMutableFields
                  { tag := 0,
                    contents := .values [.immediate { bitsAboveLsb := bits }] }))
            (by
              simp
              apply Reduce.step; apply S.switchScrutinee
              apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
              apply Reduce.step; apply S.switchScrutinee
              apply S.physicalEqualityImmediates
              rw [if_pos even]
              apply Reduce.step; apply S.switchImmediate; rfl
              apply Reduce.step; apply S.makeBlock; rfl
              apply Reduce.alreadyReduced)
          exact
            PER.OxCamlOption.some
              (PER.RefinedImmediate.refinedImm (lsbZeroIfModTwoZero even))
        · obtain ⟨⟩ := S.deterministic reduction
            (v' := .immediate { bitsAboveLsb := 0 })
            (by
              simp
              apply Reduce.step; apply S.switchScrutinee
              apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
              apply Reduce.step; apply S.switchScrutinee
              apply S.physicalEqualityImmediates
              rw [if_neg even]
              apply Reduce.step; apply S.switchImmediate; rfl
              apply Reduce.alreadyReduced)
          exact PER.OxCamlOption.none
    · constructor
      · constructor
        apply ifInputRelationIsEqualityThenDiagonalSufficesForExtensionality
        · rintro _ _ ⟨⟩; rfl
        · rintro _ output ⟨⟩ reduction
          simp at reduction
          cases S.deterministic reduction .alreadyReduced
          exact PER.Immediate.imm
      · constructor
  · simp; intro i iIsInt iIsOdd
    cases iIsInt with | @imm i =>
    have iModTwoReducesToOne
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 1#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsOdd
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
      apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues; simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have odd : i.srem 2#63 = 1#63 := by
      split at iModTwoReducesToOne
      · assumption
      · simp at iModTwoReducesToOne
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [odd]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchImmediate; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues; simp
    apply Reduce.step; apply S.camlEqualImmediates; simp
    apply Reduce.alreadyReduced
  · simp; intro i iIsInt iIsOdd
    cases iIsInt with | @imm i =>
    have iModTwoReducesToOne
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 1#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsOdd
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
      apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues; simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have odd : i.srem 2#63 = 1#63 := by
      split at iModTwoReducesToOne
      · assumption
      · simp at iModTwoReducesToOne
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [odd]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.switchImmediate; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues; simp
    apply Reduce.step; apply S.camlEqualImmediates; simp
    apply Reduce.alreadyReduced
  · simp; intro i iIsInt iIsEven
    cases iIsInt with | @imm i =>
    have iModTwoReducesToZero
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 0#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsEven
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
      apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues; simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have even : i.srem 2#63 = 0#63 := by
      split at iModTwoReducesToZero
      · assumption
      · simp at iModTwoReducesToZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [even]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchImmediate; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.makeBlock; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; fail
    all_goals sorry
  · simp; intro i iIsInt iIsEven
    cases iIsInt with | @imm i =>
    have iModTwoReducesToZero
        : Value.immediate ⟨1⟩ =
          .immediate ⟨if i.srem 2#63 = 0#63 then 1#63 else 0#63⟩ := by
      apply S.deterministic iIsEven
      apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
      apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
      apply Reduce.step; apply S.applyFunc; apply S.function
      apply Reduce.step; apply S.applyValues; simp
      apply Reduce.step; apply S.camlEqualImmediates; simp
      apply Reduce.alreadyReduced
    have even : i.srem 2#63 = 0#63 := by
      split at iModTwoReducesToZero
      · assumption
      · simp at iModTwoReducesToZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchScrutinee; apply S.physicalEqualityImmediates; simp [even]
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.switchImmediate; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; apply S.applyArg; apply S.makeBlock; rfl; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyArg; fail
    all_goals sorry
  · simp; intro e iIsEvenImm
    cases iIsEvenImm with | @refinedImm i lsbIsZero =>
    have modTwoIsZero := modTwoZeroIfLsbZero lsbIsZero; simp at modTwoIsZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues; simp
    apply Reduce.step; apply S.camlEqualImmediates; simp [modTwoIsZero]
    apply Reduce.alreadyReduced
  · simp; intro e iIsEvenImm
    cases iIsEvenImm with | @refinedImm i lsbIsZero =>
    have modTwoIsZero := modTwoZeroIfLsbZero lsbIsZero; simp at modTwoIsZero
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.applyArg; apply S.modulo; decide
    apply Reduce.step; apply S.applyFunc; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyFunc; apply S.applyValues; simp
    apply Reduce.step; apply S.applyFunc; apply S.function
    apply Reduce.step; apply S.applyValues; simp
    apply Reduce.step; apply S.camlEqualImmediates; simp [modTwoIsZero]
    apply Reduce.alreadyReduced
