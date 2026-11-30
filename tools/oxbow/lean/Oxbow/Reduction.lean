import Oxbow.Model
open Oxbow.Model

namespace Oxbow.Reduction

inductive Reduce (Step : Expr → Expr → Prop) : Expr → Value → Prop where
  | alreadyReduced {v} : Reduce Step (.val v) v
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

/-- An incomplete axiomatic semantics without an elimination rule. -/
class StepRelation (Step : Expr → Expr → Prop) where
  /--
  We can't require that steps are deterministic, because they really aren't:
  for example, function arguments can be evaluated in any order, and the
  function itself may be evaluated before, after, or during its arguments'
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
  valuesCan'tStep {v e} : ¬ Step (.val v) e
  /-
  Then, each inference rule, phrased as an axiom about `Step`:
  -/
  applyArg {arg arg' : Expr}
    (step : Step arg arg') {func}
    : Step (.apply func arg) (.apply func arg')
  applyFunc {func func' : Expr}
    (step : Step func func') {arg}
    : Step (.apply func arg) (.apply func' arg)
  applyValues {body arg}
    : Step
        (.apply
          (.val
            (.indirection
              (.noMutableFields { tag := 247, contents := .closure body })))
          (.val arg))
        (body.substitute arg)
  fieldValues {fields : List Value} {index : Nat} {field : Value}
    (lookup : fields[index]? = .some field)
    : Step
        (.field
          (.val
            (.indirection
              (.noMutableFields { tag := 0, contents := .values fields })))
          index)
        (.val field)
  function {body}
    : Step
        (.function body)
        (.val
          (.indirection
            (.noMutableFields { tag := 247, contents := .closure body })))
  letBinding {bound bound'}
    (step : Step bound bound') {body}
    : Step (.letBinding bound body) (.letBinding bound' body)
  letBindingValue {bound body}
    : Step (.letBinding (.val bound) body) (body.substitute bound)
  makeBlock {expr block}
    (saturated : Primitive.makeBlock.saturated expr = .some block)
    : Step expr (.val (.indirection (.noMutableFields block)))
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
  modulo {lhs rhs : BitVec 63}
    (nonzero : rhs ≠ 0)
    : Step
        (.scalarOperation
          (.binary .int (.integral (.modulo true .signed))
            (.val (.immediate { bitsAboveLsb := lhs }))
            (.val (.immediate { bitsAboveLsb := rhs }))))
        (.val (.immediate { bitsAboveLsb := lhs.srem rhs }))
  switchScrutinee {scrutinee scrutinee'}
    (step : Step scrutinee scrutinee')
    {nImmediates nBlocks immediates blocks failAction}
    : Step
        (.switch scrutinee nImmediates nBlocks immediates blocks failAction)
        (.switch scrutinee' nImmediates nBlocks immediates blocks failAction)
  switchImmediate {scrutinee : BitVec 63} {immediates case}
    (found :
      immediates.find? (·.immediate.bitsAboveLsb = scrutinee) = .some case)
    {nImmediates nBlocks blocks failAction}
    : Step
        (.switch
          (.val (.immediate { bitsAboveLsb := scrutinee }))
          nImmediates nBlocks immediates blocks failAction)
        case.body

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
  | applyValues {body arg}
      : MinimalStepRelation
          (.apply
            (.val
              (.indirection
                (.noMutableFields { tag := 247, contents := .closure body })))
            (.val arg))
          (body.substitute arg)
  | fieldValues {fields : List Value} {index : Nat} {field : Value}
      (lookup : fields[index]? = .some field)
      : MinimalStepRelation
          (.field
            (.val
              (.indirection
                (.noMutableFields { tag := 0, contents := .values fields })))
            index)
          (.val field)
  | function {body}
      : MinimalStepRelation
          (.function body)
          (.val
            (.indirection
              (.noMutableFields { tag := 247, contents := .closure body })))
  | letBinding {bound bound'}
      (step : MinimalStepRelation bound bound') {body}
      : MinimalStepRelation (.letBinding bound body) (.letBinding bound' body)
  | letBindingValue {bound body}
      : MinimalStepRelation (.letBinding (.val bound) body) (body.substitute bound)
  | makeBlock {expr block}
      (saturated : Primitive.makeBlock.saturated expr = .some block)
      : MinimalStepRelation expr (.val (.indirection (.noMutableFields block)))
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
  | modulo {lhs rhs : BitVec 63}
      (nonzero : rhs ≠ 0)
      : MinimalStepRelation
          (.scalarOperation
            (.binary .int (.integral (.modulo true .signed))
              (.val (.immediate { bitsAboveLsb := lhs }))
              (.val (.immediate { bitsAboveLsb := rhs }))))
          (.val (.immediate { bitsAboveLsb := lhs.srem rhs }))
  | switchScrutinee {scrutinee scrutinee'}
      (step : MinimalStepRelation scrutinee scrutinee')
      {nImmediates nBlocks immediates blocks failAction}
      : MinimalStepRelation
          (.switch scrutinee nImmediates nBlocks immediates blocks failAction)
          (.switch scrutinee' nImmediates nBlocks immediates blocks failAction)
  | switchImmediate {scrutinee : BitVec 63} {immediates case}
      (found :
        immediates.find? (·.immediate.bitsAboveLsb = scrutinee) = .some case)
      {nImmediates nBlocks blocks failAction}
      : MinimalStepRelation
          (.switch
            (.val (.immediate { bitsAboveLsb := scrutinee }))
            nImmediates nBlocks immediates blocks failAction)
          case.body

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
    : expr' = .val (.indirection (.noMutableFields block)) := by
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
  | modulo =>
    cases step₂ with
    | modulo => exact .inl rfl
    | makeBlock saturated => simp at saturated
  | switchScrutinee step₁ ih =>
    cases step₂ with
    | switchScrutinee step₂ =>
      match ih step₂ with
      | .inl same => exact .inl (by rw [same])
      | .inr ⟨_, joined₁, joined₂⟩ =>
        exact .inr ⟨_, .switchScrutinee joined₁, .switchScrutinee joined₂⟩
    | switchImmediate => contradiction
    | makeBlock saturated => simp at saturated
  | switchImmediate found =>
    cases step₂ with
    | switchScrutinee step₂ => contradiction
    | switchImmediate found' =>
      rw [found] at found'; cases found'; exact .inl rfl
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
  makeBlock := .makeBlock
  physicalEqualityImmediates := .physicalEqualityImmediates
  camlEqualImmediates := .camlEqualImmediates
  modulo := .modulo
  switchScrutinee := .switchScrutinee
  switchImmediate := .switchImmediate

@[simp]
def _root_.Oxbow.Model.Expr.reduce? : Expr → Option Expr
  | .apply func arg => do
    match ← func.reduce?, ← arg.reduce? with
    | .val
        (.indirection
          (.noMutableFields { tag := 247, contents := .closure body })),
      .val argVal =>
      body.substitute argVal |>.reduce?
    | func, arg => pure (.apply func arg)
  | other => .some other
partial_fixpoint

theorem reduceRefinesSteps {e e'}
    (eReducedToE' : e.reduce? = .some e')
    {Step : _} [S : StepRelation Step]
    : Steps Step e e' := by
  refine
    Expr.reduce?.fixpoint_induct
      (motive := fun f => ∀ {e e'},
        (eReducedToE' : f e = .some e') →
        Steps Step e e')
      (Lean.Order.admissible_pi_apply _ (fun e =>
        Lean.Order.admissible_pi _ (fun e' =>
          Lean.Order.Option.admissible_eq_some _ e')))
      (fun recur ih e e' eReducedToE' => ?_)
      eReducedToE'
  simp at eReducedToE'; split at eReducedToE'
  next eReducedToE' e₁ func arg =>
    cases hf : recur func with simp [hf] at eReducedToE' | some func' =>
    cases ha : recur arg with simp [ha] at eReducedToE' | some arg' =>
    split at eReducedToE' <;> (
      apply Steps.concat; apply Steps.applyFunc; exact ih hf
      apply Steps.concat; apply Steps.applyArg; exact ih ha)
    next func'' arg'' body argVal =>
      apply Steps.trans; apply S.applyValues
      exact ih eReducedToE'
    next func'' arg'' notAnApplicationOfValues =>
      simp at eReducedToE'; subst eReducedToE'
      exact .rfl
  next e' eReducedToE' e'' eDidNotMatchAnyPreviousPatterns =>
    simp at eReducedToE'; subst eReducedToE'
    exact .rfl

theorem refineStepsAsFarAsPossible {e e' : Expr}
    (eReducedToE' : e.reduce? = .some e') {evenFurther}
    : ¬ ∀ {Step}, [S : StepRelation Step] → Step e' evenFurther := by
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
  intro evenFurther e'SteppedEvenFurther
  simp at eReducedToE'; split at eReducedToE'
  next eReducedToE' e₁ func arg =>
    cases hf : recur func with simp [hf] at eReducedToE' | some func' =>
    cases ha : recur arg with simp [ha] at eReducedToE' | some arg' =>
    split at eReducedToE'
    next func'' arg'' body argVal => exact ih eReducedToE' e'SteppedEvenFurther
    next func'' arg'' notAnApplicationOfValues =>
      simp at eReducedToE'; subst eReducedToE'
      cases e'SteppedEvenFurther with
      | @applyArg arg''' arg'''' arg'''SteppedToArg'''' func''' =>
        exact ih ha arg'''SteppedToArg''''
      | @applyFunc func''' func'''' func'''SteppedToFunc'''' arg''' =>
        exact ih hf func'''SteppedToFunc''''
      | @applyValues body argVal =>
        exact notAnApplicationOfValues _ _ rfl rfl
      | _ => sorry
  next eDidNotMatchAnyPreviousPatterns =>
    simp at eReducedToE'; subst eReducedToE'
    cases e'SteppedEvenFurther <;>
      try exact eDidNotMatchAnyPreviousPatterns _ _ rfl
    all_goals sorry

theorem reduceRefinesReduction {e v}
    (eReducedToE' : e.reduce? = .some (.val v))
    {Step : _} [S : StepRelation Step]
    : Reduce Step e v :=
  Reduce.ofSteps (reduceRefinesSteps eReducedToE')

end Oxbow.Reduction
