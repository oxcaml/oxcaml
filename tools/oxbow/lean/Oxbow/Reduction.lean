import Oxbow.Model
open Oxbow.Model

namespace Oxbow.Reduction

inductive Reduce (Step : Expr → Expr → Prop) : Expr → Value → Prop where
  | alreadyReduced {value : Value} : Reduce Step (.val value) value
  | step
      {e e' : Expr}
      (step : Step e e')
      {v : Value}
      (reduce : Reduce Step e' v)
      : Reduce Step e v

inductive Steps (Step : Expr → Expr → Prop) : Expr → Expr → Prop where
  | rfl {e} : Steps Step e e
  | trans {a b c} (ab : Step a b) (bc : Steps Step b c) : Steps Step a c

theorem Reduce.ofSteps {Step e v}
    (steps : Steps Step e (.val v))
    : Reduce Step e v := by
  generalize E : (Expr.val v) = e' at steps
  induction steps generalizing v with subst E
  | rfl => exact .alreadyReduced
  | @trans a b c ab bc ih => exact .step ab (ih rfl)

theorem Steps.concat {Step} {a b}
    (ab : Steps Step a b) {c}
    (bc : Steps Step b c)
    : Steps Step a c := by
  induction ab generalizing c with
  | rfl => exact bc
  | @trans a z b az zb ih => exact .trans az (ih bc)

@[simp]
def _root_.Oxbow.Model.Primitive.makeBlock.saturatedAfter (stack : List Value)
    : Expr → Option Block
  | .primitive (.makeBlock .immutable nFields tag) =>
    if stack.length = nFields then
      match kind : BlockKind.ofTag tag with
      | .values => .some { tag, contents := kind ▸ .values stack }
      | _ => .none
    else .none
  | .apply func (.val arg) => saturatedAfter (arg :: stack) func
  | _ => .none

@[simp]
def _root_.Oxbow.Model.Primitive.makeBlock.saturated : Expr → Option Block :=
  Primitive.makeBlock.saturatedAfter []

def _root_.Oxbow.Model.IntegralBinaryScalarOperation.reduce?
    (operation : IntegralBinaryScalarOperation)
    (lhs rhs : BitVec 63)
    : Option (BitVec 63) :=
  match operation with
  | .add => .some (lhs + rhs)
  | .modulo true .signed => if rhs = 0 then .none else .some (lhs.srem rhs)
  | _ => .none

def _root_.Oxbow.Model.BinaryScalarOperation.reduce?
    (operation : BinaryScalarOperation)
    (width : IntegralWidth)
    (lhs rhs : Value)
    : Option Value :=
  match operation, width, lhs, rhs with
  | .integral operation, .int,
    .immediate { bitsAboveLsb := lhs }, .immediate { bitsAboveLsb := rhs } =>
    (operation.reduce? lhs rhs).map fun result =>
      .immediate { bitsAboveLsb := result }
  | _, _, _, _ => .none

def _root_.Oxbow.Model.Value.selectSwitchCase?
    (immediates : List ImmediateSwitchCase)
    (blocks : List BlockSwitchCase)
    (failAction : Option Expr)
    : Value → Option Expr
  | .immediate { bitsAboveLsb } =>
    (immediates.find? (·.immediate.bitsAboveLsb = bitsAboveLsb)).map (·.body)
    <|> failAction
  | .block (.noMutableFields block) =>
    (blocks.find? (·.tag = block.tag)).map (·.body) <|> failAction
  | _ => .none

/-- An incomplete axiomatic semantics without an elimination rule. -/
class StepRelation (Step : Expr → Expr → Prop) where
  /--
  We can't require that steps are deterministic, because they really aren't:
  for example, function arguments can be reduced in any order, and the
  function itself may be reduced before, after, or during its arguments'
  evaluation. However, we can say that the overall result is deterministic, so
  we can rule out e.g. "`42` steps to `false`" in proofs without requiring a
  full elimination rule. To do so, it suffices to establish a "diamond" lemma:
  anytime one step is taken, then anytime another step is taken from the same
  starting point, either the steps produce the same result, or they can both
  step to a shared third state.
  -/
  diamond {e e₁}
    (step₁ : Step e e₁) {e₂}
    (step₂ : Step e e₂)
    : e₁ = e₂ ∨ ∃ e₃, Step e₁ e₃ ∧ Step e₂ e₃
  /-
  Another axiom, that values cannot step (in case `Step` defines extra rules):
  -/
  valuesCan'tStep {v e} : ¬ Step (.val v) e
  /-
  Then, each reduction rule, phrased as axioms about `Step`:
  -/
  applyArg {arg arg' : Expr}
    (step : Step arg arg') {func}
    : Step (.apply func arg) (.apply func arg')
  applyFunc {func func' : Expr}
    (step : Step func func') {arg}
    : Step (.apply func arg) (.apply func' arg)
  applyValues {layout : Layout} {arg}
    (layoutCanRepresentArg : layout.CanRepresent arg) {body}
    : Step
        (.apply
          (.val
            (.block
              (.noMutableFields { tag := 247, contents := .closure layout body })))
          (.val arg))
        (body.substitute arg layoutCanRepresentArg)
  fieldValues {fields : List Value} {index : Nat} {field : Value}
    (lookup : fields[index]? = .some field)
    : Step
        (.field
          (.val
            (.block
              (.noMutableFields { tag := 0, contents := .values fields })))
          index)
        (.val field)
  function {layout body}
    : Step
        (.function layout body)
        (.val
          (.block
            (.noMutableFields { tag := 247, contents := .closure layout body })))
  letBinding {bound bound'}
    (step : Step bound bound') {layout body}
    : Step (.letBinding layout bound body) (.letBinding layout bound' body)
  letBindingValue {layout : Layout} {bound}
    (layoutCanRepresentBound : layout.CanRepresent bound) {body}
    : Step
        (.letBinding layout (.val bound) body)
        (body.substitute bound layoutCanRepresentBound)
  letRec {bindings body}
    : Step (.letRec bindings body) (body.unrollRecursiveBindings bindings)
  makeBlock {expr block}
    (saturated : Primitive.makeBlock.saturated expr = .some block)
    : Step expr (.val (.block (.noMutableFields block)))
  physicalEqualityImmediates {lhs rhs : BitVec 63}
    : Step
        (.apply
          (.apply
            (.primitive .physicalEquality)
            (.val (.immediate { bitsAboveLsb := lhs })))
          (.val (.immediate { bitsAboveLsb := rhs })))
        (.val (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 }))
  camlEqualImmediates {lhs rhs : BitVec 63}
    : Step
        (.apply
          (.apply
            /- CR-soon wsturgeon: more robust than a string linker symbol? -/
            (.primitive (.cCall "caml_equal"))
            (.val (.immediate { bitsAboveLsb := lhs })))
          (.val (.immediate { bitsAboveLsb := rhs })))
        (.val (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 }))
  binaryLhs {lhs lhs'}
    (step : Step lhs lhs') {width operation rhs}
    : Step
        (.scalarOperation (.binary width operation lhs rhs))
        (.scalarOperation (.binary width operation lhs' rhs))
  binaryRhs {rhs rhs'}
    (step : Step rhs rhs') {width operation lhs}
    : Step
        (.scalarOperation (.binary width operation lhs rhs))
        (.scalarOperation (.binary width operation lhs rhs'))
  binaryValues {width operation lhs rhs result}
    (reduced : operation.reduce? width lhs rhs = .some result)
    : Step
        (.scalarOperation (.binary width operation (.val lhs) (.val rhs)))
        (.val result)
  switchScrutinee {scrutinee scrutinee'}
    (step : Step scrutinee scrutinee')
    {nImmediates nBlocks immediates blocks failAction}
    : Step
        (.switch scrutinee nImmediates nBlocks immediates blocks failAction)
        (.switch scrutinee' nImmediates nBlocks immediates blocks failAction)
  switchValue {scrutinee immediates blocks failAction next}
    (selected :
      scrutinee.selectSwitchCase? immediates blocks failAction = .some next)
    {nImmediates nBlocks}
    : Step
        (.switch
          (.val scrutinee)
          nImmediates nBlocks immediates blocks failAction)
        next

theorem StepRelation.strip {Step} [S : StepRelation Step] {e v}
    (eReducedToV : Reduce Step e v) {e'}
    (eSteppedToE' : Step e e')
    : Reduce Step e' v := by
  induction eReducedToV generalizing e' with
  | @alreadyReduced v' => cases S.valuesCan'tStep eSteppedToE'
  | @step e'' e''' e''SteppedToE''' v' e'''ReducedToV' ih =>
    match S.diamond e''SteppedToE''' eSteppedToE' with
    | .inl alreadyEqual => rw [← alreadyEqual]; exact e'''ReducedToV'
    | .inr ⟨common, e'''SteppedToCommon, e'SteppedToCommon⟩ =>
      apply Reduce.step e'SteppedToCommon
      exact ih e'''SteppedToCommon

theorem StepRelation.deterministic {Step} [S : StepRelation Step] {e v₁}
    (reduction₁ : Reduce Step e v₁) {v₂}
    (reduction₂ : Reduce Step e v₂)
    : v₁ = v₂ := by
  induction reduction₁ generalizing v₂ with
  | @alreadyReduced v₁' =>
    cases reduction₂ with
    | @alreadyReduced v₂' => rfl
    | @step e₂ e₂' step₂ v₂' reduction₂ => cases S.valuesCan'tStep step₂
  | @step e₁ e₁' step₁ v₁' reduction₁ ih =>
    apply ih
    exact S.strip reduction₂ step₁

theorem Steps.applyArg {Step} [S : StepRelation Step] {arg arg'}
    (argStepsToArg' : Steps Step arg arg') {func}
    : Steps Step (.apply func arg) (.apply func arg') := by
  induction argStepsToArg' generalizing func with
  | rfl => exact .rfl
  | @trans a b c ab bc ih => exact .trans (S.applyArg ab) ih

theorem Steps.applyFunc {Step} [S : StepRelation Step] {func func'}
    (funcStepsToFunc' : Steps Step func func') {arg}
    : Steps Step (.apply func arg) (.apply func' arg) := by
  induction funcStepsToFunc' generalizing arg with
  | rfl => exact .rfl
  | @trans a b c ab bc ih => exact .trans (S.applyFunc ab) ih

theorem Steps.letBinding {Step} [S : StepRelation Step] {bound bound'}
    (boundStepsToBound' : Steps Step bound bound') layout {body}
    : Steps Step
        (.letBinding layout bound body)
        (.letBinding layout bound' body) := by
  induction boundStepsToBound' with
  | rfl => exact .rfl
  | @trans a b c ab bc ih => exact .trans (S.letBinding ab) ih

theorem Steps.switchScrutinee {Step} [S : StepRelation Step]
    {scrutinee scrutinee'}
    (scrutineeStepsToScrutinee' : Steps Step scrutinee scrutinee')
    {nImmediates nBlocks immediates blocks failAction}
    : Steps Step
        (.switch scrutinee nImmediates nBlocks immediates blocks failAction)
        (.switch scrutinee' nImmediates nBlocks immediates blocks failAction) := by
  induction scrutineeStepsToScrutinee' with
  | rfl => exact .rfl
  | @trans a b c ab bc ih => exact .trans (S.switchScrutinee ab) ih

theorem Steps.binaryLhs {Step} [S : StepRelation Step] {lhs lhs'}
    (lhsStepsToLhs' : Steps Step lhs lhs') {width operation rhs}
    : Steps Step
        (.scalarOperation (.binary width operation lhs rhs))
        (.scalarOperation (.binary width operation lhs' rhs)) := by
  induction lhsStepsToLhs' with
  | rfl => exact .rfl
  | @trans a b c ab bc ih => exact .trans (S.binaryLhs ab) ih

theorem Steps.binaryRhs {Step} [S : StepRelation Step] {rhs rhs'}
    (rhsStepsToRhs' : Steps Step rhs rhs') {width operation lhs}
    : Steps Step
        (.scalarOperation (.binary width operation lhs rhs))
        (.scalarOperation (.binary width operation lhs rhs')) := by
  induction rhsStepsToRhs' with
  | rfl => exact .rfl
  | @trans a b c ab bc ih => exact .trans (S.binaryRhs ab) ih

/--
A copy of `StepRelation` without assuming determinism, with an elimination rule.
-/
inductive MinimalStepRelation : Expr → Expr → Prop where
  | applyArg {arg arg' : Expr}
      (step : MinimalStepRelation arg arg') {func}
      : MinimalStepRelation (.apply func arg) (.apply func arg')
  | applyFunc {func func' : Expr}
      (step : MinimalStepRelation func func') {arg}
      : MinimalStepRelation (.apply func arg) (.apply func' arg)
  | applyValues {layout : Layout} {arg}
      (layoutCanRepresentArg : layout.CanRepresent arg) {body}
      : MinimalStepRelation
          (.apply
            (.val
              (.block
                (.noMutableFields { tag := 247, contents := .closure layout body })))
            (.val arg))
          (body.substitute arg layoutCanRepresentArg)
  | fieldValues {fields : List Value} {index : Nat} {field : Value}
      (lookup : fields[index]? = .some field)
      : MinimalStepRelation
          (.field
            (.val
              (.block
                (.noMutableFields { tag := 0, contents := .values fields })))
            index)
          (.val field)
  | function {layout body}
      : MinimalStepRelation
          (.function layout body)
          (.val
            (.block
              (.noMutableFields { tag := 247, contents := .closure layout body })))
  | letBinding {bound bound'}
      (step : MinimalStepRelation bound bound') {layout body}
      : MinimalStepRelation
          (.letBinding layout bound body)
          (.letBinding layout bound' body)
  | letBindingValue {layout : Layout} {bound}
      (layoutCanRepresentBound : layout.CanRepresent bound) {body}
      : MinimalStepRelation
          (.letBinding layout (.val bound) body)
          (body.substitute bound layoutCanRepresentBound)
  | letRec {bindings body}
      : MinimalStepRelation
          (.letRec bindings body)
          (body.unrollRecursiveBindings bindings)
  | makeBlock {expr block}
      (saturated : Primitive.makeBlock.saturated expr = .some block)
      : MinimalStepRelation expr (.val (.block (.noMutableFields block)))
  | physicalEqualityImmediates {lhs rhs : BitVec 63}
      : MinimalStepRelation
          (.apply
            (.apply
              (.primitive .physicalEquality)
              (.val (.immediate { bitsAboveLsb := lhs })))
            (.val (.immediate { bitsAboveLsb := rhs })))
          (.val (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 }))
  | camlEqualImmediates {lhs rhs : BitVec 63}
      : MinimalStepRelation
          (.apply
            (.apply
              (.primitive (.cCall "caml_equal"))
              (.val (.immediate { bitsAboveLsb := lhs })))
            (.val (.immediate { bitsAboveLsb := rhs })))
          (.val (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 }))
  | binaryLhs {lhs lhs'}
      (step : MinimalStepRelation lhs lhs') {width operation rhs}
      : MinimalStepRelation
          (.scalarOperation (.binary width operation lhs rhs))
          (.scalarOperation (.binary width operation lhs' rhs))
  | binaryRhs {rhs rhs'}
      (step : MinimalStepRelation rhs rhs') {width operation lhs}
      : MinimalStepRelation
          (.scalarOperation (.binary width operation lhs rhs))
          (.scalarOperation (.binary width operation lhs rhs'))
  | binaryValues {width operation lhs rhs result}
      (reduced : operation.reduce? width lhs rhs = .some result)
      : MinimalStepRelation
          (.scalarOperation (.binary width operation (.val lhs) (.val rhs)))
          (.val result)
  | switchScrutinee {scrutinee scrutinee'}
      (step : MinimalStepRelation scrutinee scrutinee')
      {nImmediates nBlocks immediates blocks failAction}
      : MinimalStepRelation
          (.switch scrutinee nImmediates nBlocks immediates blocks failAction)
          (.switch scrutinee' nImmediates nBlocks immediates blocks failAction)
  | switchValue {scrutinee immediates blocks failAction next}
      (selected :
        scrutinee.selectSwitchCase? immediates blocks failAction = .some next)
      {nImmediates nBlocks}
      : MinimalStepRelation
          (.switch
            (.val scrutinee)
            nImmediates nBlocks immediates blocks failAction)
          next

@[grind ., simp]
theorem MinimalStepRelation.valuesCan'tStep {v e}
    : ¬ MinimalStepRelation (.val v) e :=
  nofun

theorem _root_.Oxbow.Model.Primitive.makeBlock.saturatedAfter.sameArity
    {stack expr block stack' block'}
    (saturated : Primitive.makeBlock.saturatedAfter stack expr = .some block)
    (saturated' : Primitive.makeBlock.saturatedAfter stack' expr = .some block')
    : stack.length = stack'.length := by
  fun_induction Primitive.makeBlock.saturatedAfter stack expr
    generalizing stack'
  case case1 =>
    simp only [Primitive.makeBlock.saturatedAfter] at saturated'
    split at saturated' <;> simp_all
  case case4 ih =>
    simp only [Primitive.makeBlock.saturatedAfter] at saturated'
    simpa using ih saturated saturated'
  all_goals nomatch saturated

theorem MinimalStepRelation.unsaturatedCan'tStep {expr expr'} (step : MinimalStepRelation expr expr')
    {stack block}
    (saturated : Primitive.makeBlock.saturatedAfter stack expr = .some block)
    : stack = [] := by
  induction step generalizing stack with
  | @applyArg arg _ step =>
    cases arg <;> simp at saturated
    nomatch step
  | @applyFunc _ _ _ arg ih =>
    cases arg <;> simp at saturated
    nomatch ih saturated
  | makeBlock saturated' =>
    have := Primitive.makeBlock.saturatedAfter.sameArity saturated saturated'
    simp_all
  | _ => simp at saturated

theorem MinimalStepRelation.onlyMakeBlock {expr block expr'}
    (saturated : Primitive.makeBlock.saturated expr = .some block)
    (step : MinimalStepRelation expr expr')
    : expr' = .val (.block (.noMutableFields block)) := by
  cases step with
  | @applyArg arg _ step =>
    cases arg <;> simp at saturated
    nomatch step
  | @applyFunc _ _ step arg =>
    cases arg <;> simp at saturated
    nomatch step.unsaturatedCan'tStep saturated
  | makeBlock saturated' =>
    rw [saturated] at saturated'
    cases saturated'
    rfl
  | _ => simp at saturated

theorem MinimalStepRelation.diamond {e e₁}
    (step₁ : MinimalStepRelation e e₁) {e₂}
    (step₂ : MinimalStepRelation e e₂)
    : e₁ = e₂ ∨
      ∃ e₃,
        MinimalStepRelation e₁ e₃ ∧
        MinimalStepRelation e₂ e₃ := by
  induction step₁ generalizing e₂ with
  | applyArg step₁ ih =>
    cases step₂ with
    | applyArg step₂ =>
      specialize ih step₂
      match ih with
      | .inl ih => subst ih; left; rfl
      | .inr ⟨joined, joined₁, joined₂⟩ =>
        exact .inr ⟨_, .applyArg joined₁, .applyArg joined₂⟩
    | applyFunc step₂ =>
      exact .inr ⟨_, .applyFunc step₂, .applyArg step₁⟩
    | applyValues => simp_all only [valuesCan'tStep]
    | makeBlock saturated =>
      exact .inl (MinimalStepRelation.onlyMakeBlock saturated (.applyArg step₁))
    | physicalEqualityImmediates => simp_all only [valuesCan'tStep]
    | camlEqualImmediates => simp_all only [valuesCan'tStep]
  | applyFunc step₁ ih =>
    cases step₂ with
    | applyFunc step₂ =>
      specialize ih step₂
      match ih with
      | .inl ih => subst ih; left; rfl
      | .inr ⟨joined, joined₁, joined₂⟩ =>
        exact .inr ⟨_, .applyFunc joined₁, .applyFunc joined₂⟩
    | applyArg step₂ =>
      exact .inr ⟨_, .applyArg step₂, .applyFunc step₁⟩
    | applyValues => simp_all only [valuesCan'tStep]
    | makeBlock saturated =>
      exact .inl (MinimalStepRelation.onlyMakeBlock saturated (.applyFunc step₁))
    | physicalEqualityImmediates =>
      cases step₁ with
      | applyArg step₁ => simp_all only [valuesCan'tStep]
      | applyFunc step₁ =>
        cases step₁ with
        | makeBlock saturated => simp at saturated
      | makeBlock saturated => simp at saturated
    | camlEqualImmediates =>
      cases step₁ with
      | applyArg step₁ => simp_all only [valuesCan'tStep]
      | applyFunc step₁ =>
        cases step₁ with
        | makeBlock saturated => simp at saturated
      | makeBlock saturated => simp at saturated
  | applyValues =>
    cases step₂ with
    | applyArg step₂ => simp_all only [valuesCan'tStep]
    | applyFunc step₂ => simp_all only [valuesCan'tStep]
    | applyValues => simp_all only [and_self, true_or]
    | makeBlock saturated => simp at saturated
  | fieldValues lookup =>
    cases step₂ with
    | fieldValues lookup' =>
      left; simp_all only [Option.some.injEq]
    | makeBlock saturated => simp at saturated
  | function =>
    cases step₂ with
    | function => exact .inl rfl
    | makeBlock saturated => simp at saturated
  | letBinding step₁ ih =>
    cases step₂ with
    | letBinding step₂ =>
      match ih step₂ with
      | .inl same => exact .inl (by rw [same])
      | .inr ⟨joined, joined₁, joined₂⟩ =>
        exact .inr ⟨_, .letBinding joined₁, .letBinding joined₂⟩
    | letBindingValue => contradiction
    | makeBlock saturated => simp at saturated
  | letBindingValue =>
    cases step₂ with
    | letBinding step₂ => contradiction
    | letBindingValue => exact .inl rfl
    | makeBlock saturated => simp at saturated
  | letRec =>
    cases step₂ with
    | letRec => exact .inl rfl
    | makeBlock saturated => simp at saturated
  | makeBlock saturated => exact .inl (MinimalStepRelation.onlyMakeBlock saturated step₂).symm
  | physicalEqualityImmediates =>
    cases step₂ with
    | applyArg step₂ => simp_all only [valuesCan'tStep]
    | applyFunc step₂ =>
      cases step₂ with
      | applyArg step₂ => simp_all only [valuesCan'tStep]
      | applyFunc step₂ =>
        cases step₂ with
        | makeBlock saturated => simp at saturated
      | makeBlock saturated => simp at saturated
    | physicalEqualityImmediates => exact .inl rfl
    | makeBlock saturated => simp at saturated
  | camlEqualImmediates =>
    cases step₂ with
    | applyArg step₂ => simp_all only [valuesCan'tStep]
    | applyFunc step₂ =>
      cases step₂ with
      | applyArg step₂ => simp_all only [valuesCan'tStep]
      | applyFunc step₂ =>
        cases step₂ with
        | makeBlock saturated => simp at saturated
      | makeBlock saturated => simp at saturated
    | camlEqualImmediates => exact .inl rfl
    | makeBlock saturated => simp at saturated
  | binaryLhs step₁ ih =>
    cases step₂ with
    | binaryLhs step₂ =>
      match ih step₂ with
      | .inl same => exact .inl (by rw [same])
      | .inr ⟨_, joined₁, joined₂⟩ =>
        exact .inr ⟨_, .binaryLhs joined₁, .binaryLhs joined₂⟩
    | binaryRhs step₂ =>
      exact .inr ⟨_, .binaryRhs step₂, .binaryLhs step₁⟩
    | binaryValues => contradiction
    | makeBlock saturated => simp at saturated
  | binaryRhs step₁ ih =>
    cases step₂ with
    | binaryLhs step₂ =>
      exact .inr ⟨_, .binaryLhs step₂, .binaryRhs step₁⟩
    | binaryRhs step₂ =>
      match ih step₂ with
      | .inl same => exact .inl (by rw [same])
      | .inr ⟨_, joined₁, joined₂⟩ =>
        exact .inr ⟨_, .binaryRhs joined₁, .binaryRhs joined₂⟩
    | binaryValues => contradiction
    | makeBlock saturated => simp at saturated
  | binaryValues reduced =>
    cases step₂ with
    | binaryLhs step₂ => contradiction
    | binaryRhs step₂ => contradiction
    | binaryValues reduced' =>
      rw [reduced] at reduced'; cases reduced'; exact .inl rfl
    | makeBlock saturated => simp at saturated
  | switchScrutinee step₁ ih =>
    cases step₂ with
    | switchScrutinee step₂ =>
      match ih step₂ with
      | .inl same => exact .inl (by rw [same])
      | .inr ⟨_, joined₁, joined₂⟩ =>
        exact .inr ⟨_, .switchScrutinee joined₁, .switchScrutinee joined₂⟩
    | switchValue => contradiction
    | makeBlock saturated => simp at saturated
  | switchValue selected =>
    cases step₂ with
    | switchScrutinee step₂ => contradiction
    | switchValue selected' =>
      rw [selected] at selected'; cases selected'; exact .inl rfl
    | makeBlock saturated => simp at saturated

instance MinimalStepRelation.isStepRelation
    : StepRelation MinimalStepRelation where
  diamond := MinimalStepRelation.diamond
  valuesCan'tStep := MinimalStepRelation.valuesCan'tStep
  applyArg := .applyArg
  applyFunc := .applyFunc
  applyValues := .applyValues
  fieldValues := .fieldValues
  function := .function
  letBinding := .letBinding
  letBindingValue := .letBindingValue
  letRec := .letRec
  makeBlock := .makeBlock
  physicalEqualityImmediates := .physicalEqualityImmediates
  camlEqualImmediates := .camlEqualImmediates
  binaryLhs := .binaryLhs
  binaryRhs := .binaryRhs
  binaryValues := .binaryValues
  switchScrutinee := .switchScrutinee
  switchValue := .switchValue

def _root_.Oxbow.Model.Expr.primitiveResult? : Expr → Option Value
  | .apply
      (.apply
        (.primitive .physicalEquality)
        (.val (.immediate { bitsAboveLsb := lhs })))
      (.val (.immediate { bitsAboveLsb := rhs })) =>
    .some (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 })
  | .apply
      (.apply
        (.primitive (.cCall "caml_equal"))
        (.val (.immediate { bitsAboveLsb := lhs })))
      (.val (.immediate { bitsAboveLsb := rhs })) =>
    .some (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 })
  | .scalarOperation (.binary width operation (.val lhs) (.val rhs)) =>
    operation.reduce? width lhs rhs
  | expr =>
    Primitive.makeBlock.saturated expr
    |>.map (.block <| .noMutableFields ·)

theorem _root_.Oxbow.Model.Expr.primitiveResult?.steps {e v}
    (eIsPrimitive : e.primitiveResult? = .some v)
    {Step} [S : StepRelation Step]
    : Step e (.val v) := by
  unfold Expr.primitiveResult? at eIsPrimitive
  split at eIsPrimitive
  · cases eIsPrimitive; exact S.physicalEqualityImmediates
  · cases eIsPrimitive; exact S.camlEqualImmediates
  · exact S.binaryValues eIsPrimitive
  · obtain ⟨block, saturated, rfl⟩ := Option.map_eq_some_iff.mp eIsPrimitive
    exact S.makeBlock saturated

theorem _root_.Oxbow.Model.Expr.primitiveResult?.notSaturated {e}
    (eIsNotPrimitive : e.primitiveResult? = .none)
    : Primitive.makeBlock.saturated e = .none := by
  unfold Expr.primitiveResult? at eIsNotPrimitive
  split at eIsNotPrimitive
  · cases eIsNotPrimitive
  · cases eIsNotPrimitive
  · simp
  · simpa using eIsNotPrimitive

def _root_.Oxbow.Model.Expr.afterPrimitive (e : Expr) : Expr :=
  match e.primitiveResult? with
  | .some v => .val v
  | .none => e

theorem Steps.afterPrimitive {Step} [S : StepRelation Step] {e}
    : Steps Step e e.afterPrimitive := by
  unfold Expr.afterPrimitive
  split
  next v eIsPrimitive => exact .trans (Expr.primitiveResult?.steps eIsPrimitive) .rfl
  next => exact .rfl

@[simp]
def _root_.Oxbow.Model.Expr.reduceStep? (recurse : Expr → Option Expr)
    : Expr → Option Expr
  | .apply func arg => do
    match ← recurse func, ← recurse arg with
    | .val
        (.block
          (.noMutableFields { tag := 247, contents := .closure layout body })),
      .val argVal =>
      if layoutCanRepresentArg : layout.CanRepresent argVal
      then body.substitute argVal layoutCanRepresentArg |> recurse
      else .none
    | func, arg => pure (Expr.apply func arg).afterPrimitive
  | .field
      (.val
        (.block
          (.noMutableFields { tag := 0, contents := .values fields })))
      index =>
    match fields[index]? with
    | .some field => pure (.val field)
    | .none =>
      pure
        (.field
          (.val
            (.block
              (.noMutableFields { tag := 0, contents := .values fields })))
          index)
  | .function layout body =>
    pure
      (.val
        (.block
          (.noMutableFields { tag := 247, contents := .closure layout body })))
  | .letBinding layout bound body => do
    match ← recurse bound with
    | .val boundVal =>
      if layoutCanRepresentBound : layout.CanRepresent boundVal
      then body.substitute boundVal layoutCanRepresentBound |> recurse
      else .none
    | bound => pure (.letBinding layout bound body)
  | .letRec bindings body => body.unrollRecursiveBindings bindings |> recurse
  | .scalarOperation (.binary width operation lhs rhs) => do
    let lhs ← recurse lhs
    let rhs ← recurse rhs
    pure (Expr.scalarOperation (.binary width operation lhs rhs)).afterPrimitive
  | .switch scrutinee nImmediates nBlocks immediates blocks failAction => do
    match ← recurse scrutinee with
    | .val scrutinee =>
      match scrutinee.selectSwitchCase? immediates blocks failAction with
      | .some next => recurse next
      | .none =>
        pure
          (.switch
            (.val scrutinee)
            nImmediates nBlocks immediates blocks failAction)
    | scrutinee =>
      pure (.switch scrutinee nImmediates nBlocks immediates blocks failAction)
  | other => pure other.afterPrimitive

open Lean.Order in
theorem _root_.Oxbow.Model.Expr.reduceStep?.monotoneInRecursion
    : monotone Expr.reduceStep? := by
  apply monotone_of_monotone_apply
  intro e
  unfold Expr.reduceStep?
  split <;>
    repeat
      first
      | monotonicity
      | exact monotone_apply _ _ monotone_id
      | apply monotone_of_monotone_apply; intro _; split

open Lean.Order in
@[partial_fixpoint_monotone]
theorem _root_.Oxbow.Model.Expr.reduceStep?.monotone {α : Sort _} [PartialOrder α]
    (f : α → Expr → Option Expr) (monotoneF : monotone f) (e : Expr)
    : monotone (fun x => Expr.reduceStep? (f x) e) :=
  monotone_apply e _ (monotone_compose monotoneF Expr.reduceStep?.monotoneInRecursion)

def _root_.Oxbow.Model.Expr.reduce? (e : Expr) : Option Expr :=
  e.reduceStep? (·.reduce?)
partial_fixpoint

def _root_.Oxbow.Model.Expr.reduceWithFuel? : Nat → Expr → Option Expr
  | .zero, _ => .none
  | .succ fuelRemaining, e => e.reduceStep? (·.reduceWithFuel? fuelRemaining)

@[simp]
def _root_.Oxbow.Model.Expr.reduceToValue? (expr : Expr) : Option Value :=
  match expr.reduce? with
  | .some (.val v) => .some v
  | _ => .none

@[simp]
def _root_.Oxbow.Model.Expr.reduceToValue! (expr : Expr) : Value :=
  match expr.reduce? with
  | .some (.val v) => v
  | .some e => panic! s!"got stuck at `{repr e}`"
  | .none => panic! "diverged"

theorem _root_.Oxbow.Model.Expr.reduceStep?.refinesSteps
    {Step : _} [S : StepRelation Step] {recur : Expr → Option Expr}
    (ih : ∀ {e e'}, recur e = .some e' → Steps Step e e')
    {e e'} (eReducedToE' : e.reduceStep? recur = .some e')
    : Steps Step e e' := by
  simp at eReducedToE'; split at eReducedToE'
  next =>
    rename_i func arg
    cases hf : recur func with simp [hf] at eReducedToE' | some func' =>
    cases ha : recur arg with simp [ha] at eReducedToE' | some arg' =>
    apply Steps.concat (Steps.applyFunc (ih hf))
    apply Steps.concat (Steps.applyArg (ih ha))
    split at eReducedToE'
    next =>
      split at eReducedToE'
      next layoutCanRepresentArg =>
        exact .trans (S.applyValues layoutCanRepresentArg) (ih eReducedToE')
      next => cases eReducedToE'
    next => cases eReducedToE'; exact Steps.afterPrimitive
  next =>
    split at eReducedToE'
    next =>
      rename_i lookup
      cases eReducedToE'
      exact .trans (S.fieldValues lookup) .rfl
    next => cases eReducedToE'; exact .rfl
  next => cases eReducedToE'; exact .trans S.function .rfl
  next =>
    rename_i layout bound body
    cases hb : recur bound with simp [hb] at eReducedToE' | some bound' =>
    apply Steps.concat (Steps.letBinding (ih hb) layout)
    split at eReducedToE'
    next =>
      split at eReducedToE'
      next layoutCanRepresentBound =>
        exact .trans (S.letBindingValue layoutCanRepresentBound) (ih eReducedToE')
      next => cases eReducedToE'
    next => cases eReducedToE'; exact .rfl
  next =>
    apply Steps.trans S.letRec
    simpa using ih eReducedToE'
  next =>
    rename_i width operation lhs rhs
    cases hl : recur lhs with simp [hl] at eReducedToE' | some lhs' =>
    cases hr : recur rhs with simp [hr] at eReducedToE' | some rhs' =>
    apply Steps.concat (Steps.binaryLhs (ih hl))
    apply Steps.concat (Steps.binaryRhs (ih hr))
    cases eReducedToE'
    exact Steps.afterPrimitive
  next =>
    rename_i scrutinee nImmediates nBlocks immediates blocks failAction
    cases hs : recur scrutinee with simp [hs] at eReducedToE' | some scrutinee' =>
    apply Steps.concat (Steps.switchScrutinee (ih hs))
    split at eReducedToE'
    next =>
      split at eReducedToE'
      next =>
        rename_i selected
        exact .trans (S.switchValue selected) (ih eReducedToE')
      next => cases eReducedToE'; exact .rfl
    next => cases eReducedToE'; exact .rfl
  next => cases eReducedToE'; exact Steps.afterPrimitive

theorem _root_.Oxbow.Model.Expr.reduce?.refinesSteps {e e'}
    (eReducedToE' : e.reduce? = .some e')
    {Step : _} [S : StepRelation Step]
    : Steps Step e e' :=
  Expr.reduce?.fixpoint_induct
    (motive := fun f => ∀ {e e'},
      (eReducedToE' : f e = .some e') →
      Steps Step e e')
    (Lean.Order.admissible_pi_apply _ (fun _ =>
      Lean.Order.admissible_pi _ (fun e' =>
        Lean.Order.Option.admissible_eq_some _ e')))
    (fun _ ih _ _ eReducedToE' => Expr.reduceStep?.refinesSteps ih eReducedToE')
    eReducedToE'

theorem _root_.Oxbow.Model.Expr.reduceWithFuel?.refinesSteps {fuel e e'}
    (eReducedToE' : e.reduceWithFuel? fuel = .some e')
    {Step : _} [S : StepRelation Step]
    : Steps Step e e' := by
  induction fuel generalizing e e' with
  | zero => cases eReducedToE'
  | succ fuelRemaining ih =>
    rw [Expr.reduceWithFuel?] at eReducedToE'
    exact Expr.reduceStep?.refinesSteps ih eReducedToE'

theorem _root_.Oxbow.Model.Expr.reduce?.stepsAsFarAsPossible {e e' : Expr}
    (eReducedToE' : e.reduce? = .some e') {evenFurther}
    : ¬ ∀ {Step}, [StepRelation Step] → Step e' evenFurther := by
  intro e'SteppedEvenFurther
  specialize @e'SteppedEvenFurther _ MinimalStepRelation.isStepRelation
  revert e'SteppedEvenFurther evenFurther
  refine
    Expr.reduce?.fixpoint_induct
      (motive := fun f => ∀ {e e'},
        (eReducedToE' : f e = .some e') →
        ∀ {evenFurther}, ¬ MinimalStepRelation e' evenFurther)
      (Lean.Order.admissible_pi_apply _ (fun e =>
        Lean.Order.admissible_pi _ (fun e' =>
          Lean.Order.Option.admissible_eq_some _ e')))
      (fun recur ih e e' eReducedToE' => ?_)
      eReducedToE'
  intro evenFurther step
  simp at eReducedToE'; split at eReducedToE'
  next =>
    rename_i func arg
    cases hf : recur func with simp [hf] at eReducedToE' | some func' =>
    cases ha : recur arg with simp [ha] at eReducedToE' | some arg' =>
    split at eReducedToE'
    next =>
      split at eReducedToE'
      next => exact ih eReducedToE' step
      next => cases eReducedToE'
    next =>
      rename_i notAnApplicationOfValues
      cases eReducedToE'
      unfold Expr.afterPrimitive at step
      split at step
      next => exact MinimalStepRelation.valuesCan'tStep step
      next =>
        rename_i notPrimitive
        cases step with
        | applyArg step => exact ih ha step
        | applyFunc step => exact ih hf step
        | applyValues => exact notAnApplicationOfValues _ _ _ rfl rfl
        | makeBlock saturated =>
          rw [Expr.primitiveResult?.notSaturated notPrimitive] at saturated
          cases saturated
        | physicalEqualityImmediates =>
          simp [Expr.primitiveResult?] at notPrimitive
        | camlEqualImmediates => simp [Expr.primitiveResult?] at notPrimitive
  next =>
    split at eReducedToE'
    next => cases eReducedToE'; exact MinimalStepRelation.valuesCan'tStep step
    next =>
      rename_i noField
      cases eReducedToE'
      cases step with
      | fieldValues lookup => rw [noField] at lookup; cases lookup
      | makeBlock saturated => simp at saturated
  next => cases eReducedToE'; exact MinimalStepRelation.valuesCan'tStep step
  next =>
    rename_i bound body
    cases hb : recur bound with simp [hb] at eReducedToE' | some bound' =>
    split at eReducedToE'
    next =>
      split at eReducedToE'
      next => exact ih eReducedToE' step
      next => cases eReducedToE'
    next =>
      rename_i notAValue
      cases eReducedToE'
      cases step with
      | letBinding step => exact ih hb step
      | letBindingValue => exact notAValue _ rfl
      | makeBlock saturated => simp at saturated
  next => exact ih eReducedToE' step
  next =>
    rename_i width operation lhs rhs
    cases hl : recur lhs with simp [hl] at eReducedToE' | some lhs' =>
    cases hr : recur rhs with simp [hr] at eReducedToE' | some rhs' =>
    cases eReducedToE'
    unfold Expr.afterPrimitive at step
    split at step
    next => exact MinimalStepRelation.valuesCan'tStep step
    next =>
      rename_i notPrimitive
      cases step with
      | binaryLhs step => exact ih hl step
      | binaryRhs step => exact ih hr step
      | binaryValues reduced =>
        simp [Expr.primitiveResult?, reduced] at notPrimitive
      | makeBlock saturated => simp at saturated
  next =>
    rename_i scrutinee nImmediates nBlocks immediates blocks failAction
    cases hs : recur scrutinee with simp [hs] at eReducedToE' | some scrutinee' =>
    split at eReducedToE'
    next =>
      split at eReducedToE'
      next => exact ih eReducedToE' step
      next =>
        rename_i notSelected
        cases eReducedToE'
        cases step with
        | switchScrutinee step => exact MinimalStepRelation.valuesCan'tStep step
        | switchValue selected => rw [notSelected] at selected; cases selected
        | makeBlock saturated => simp at saturated
    next =>
      rename_i notAValue
      cases eReducedToE'
      cases step with
      | switchScrutinee step => exact ih hs step
      | switchValue => exact notAValue _ rfl
      | makeBlock saturated => simp at saturated
  next =>
    rename_i notApply notField notFunction notLet notLetRec notBinary notSwitch
    cases eReducedToE'
    unfold Expr.afterPrimitive at step
    split at step
    next => exact MinimalStepRelation.valuesCan'tStep step
    next =>
      rename_i notPrimitive
      cases step with
      | applyArg => exact notApply _ _ rfl
      | applyFunc => exact notApply _ _ rfl
      | applyValues => exact notApply _ _ rfl
      | fieldValues => exact notField _ _ rfl
      | function => exact notFunction _ _ rfl
      | letBinding => exact notLet _ _ _ rfl
      | letBindingValue => exact notLet _ _ _ rfl
      | letRec => exact notLetRec _ _ rfl
      | makeBlock saturated =>
        rw [Expr.primitiveResult?.notSaturated notPrimitive] at saturated
        cases saturated
      | physicalEqualityImmediates => exact notApply _ _ rfl
      | camlEqualImmediates => exact notApply _ _ rfl
      | binaryLhs => exact notBinary _ _ _ _ rfl
      | binaryRhs => exact notBinary _ _ _ _ rfl
      | binaryValues => exact notBinary _ _ _ _ rfl
      | switchScrutinee => exact notSwitch _ _ _ _ _ _ rfl
      | switchValue => exact notSwitch _ _ _ _ _ _ rfl

theorem _root_.Oxbow.Model.Expr.reduce?.refinesReduction {e v}
    (eReducedToV : e.reduce? = .some (.val v))
    {Step : _} [S : StepRelation Step]
    : Reduce Step e v :=
  Reduce.ofSteps (Expr.reduce?.refinesSteps eReducedToV)

theorem _root_.Oxbow.Model.Expr.reduceWithFuel?.refinesReduction {fuel e v}
    (eReducedToV : e.reduceWithFuel? fuel = .some (.val v))
    {Step : _} [S : StepRelation Step]
    : Reduce Step e v :=
  Reduce.ofSteps (Expr.reduceWithFuel?.refinesSteps eReducedToV)

theorem _root_.Oxbow.Model.Expr.reduceToValue?.refinesReduction {e v}
    (eReducedToV : e.reduceToValue? = .some v)
    {Step : _} [S : StepRelation Step]
    : Reduce Step e v := by
  simp at eReducedToV; split at eReducedToV <;> simp at eReducedToV
  apply Expr.reduce?.refinesReduction
  rw [← eReducedToV]
  assumption

def _root_.Oxbow.Model.Expr.reduceToValueWithFuel? (fuel : Nat) (e : Expr) : Option Value :=
  match e.reduceWithFuel? fuel with
  | .some (.val v) => .some v
  | _ => .none

theorem _root_.Oxbow.Model.Expr.reduceToValueWithFuel?.refinesReduction
    {Step} [S : StepRelation Step] {fuel e v}
    (reduced : e.reduceToValueWithFuel? fuel = .some v)
    : Reduce Step e v := by
  unfold Expr.reduceToValueWithFuel? at reduced
  split at reduced
  next reducedToValue =>
    cases reduced
    exact Expr.reduceWithFuel?.refinesReduction reducedToValue
  next => cases reduced

@[irreducible]
def _root_.Oxbow.Model.Expr.reduceToValueWithFuel! (fuel : Nat) (e : Expr) : Value :=
  match e.reduceWithFuel? fuel with
  | .some (.val v) => v
  | .some e => panic! s!"got stuck at `{repr e}`"
  | .none => panic! "ran out of fuel"

theorem Reduce.withFuel {Step} [S : StepRelation Step] {e v}
    (reduction : Reduce Step e v) {fuel}
    (reduces : e.reduceToValueWithFuel? fuel = .some (e.reduceToValueWithFuel! fuel))
    : v = e.reduceToValueWithFuel! fuel :=
  S.deterministic reduction (Expr.reduceToValueWithFuel?.refinesReduction reduces)

theorem Reduce.bindWithFuel {Step} [S : StepRelation Step] {e v}
    (reduction : Reduce Step e v) {fuel α} {f : Value → Option α} {a}
    (computed : (e.reduceToValueWithFuel? fuel).bind f = some a)
    : f v = some a := by
  obtain ⟨_, reduced, result⟩ := Option.bind_eq_some_iff.mp computed
  rw [S.deterministic reduction (Expr.reduceToValueWithFuel?.refinesReduction reduced)]
  exact result

open Lean Elab Tactic in
macro "kernel_rfl" : tactic =>
  `(tactic| as_aux_lemma => run_tac liftMetaFinishingTactic (·.refl (check := false)))

theorem Reduce.toSteps {Step e v} (reduction : Reduce Step e v)
    : Steps Step e (.val v) := by
  induction reduction with
  | alreadyReduced => exact .rfl
  | step step _ steps => exact .trans step steps

theorem Reduce.afterSteps {Step e e' v}
    (steps : Steps Step e e') (reduction : Reduce Step e' v)
    : Reduce Step e v := by
  induction steps with
  | rfl => exact reduction
  | trans step _ reduces => exact .step step (reduces reduction)

end Oxbow.Reduction
