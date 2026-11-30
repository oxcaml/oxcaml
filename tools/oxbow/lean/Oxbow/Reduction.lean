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
  full elimination rule.
  -/
  deterministic {e v}
    (reduction : Reduce Step e v) {v'}
    (reduction' : Reduce Step e v')
    : v = v'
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

/--
A copy of `StepRelation` without assuming determinism, with an elimination rule.
-/
inductive Step' : Expr → Expr → Prop where
  | applyArg {arg arg' : Expr}
      (step : Step' arg arg') {func}
      : Step' (.apply func arg) (.apply func arg')
  | applyFunc {func func' : Expr}
      (step : Step' func func') {arg}
      : Step' (.apply func arg) (.apply func' arg)
  | applyValues {body arg}
      : Step'
          (.apply
            (.val
              (.indirection
                (.noMutableFields { tag := 247, contents := .closure body })))
            (.val arg))
          (body.substitute arg)
  | fieldValues {fields : List Value} {index : Nat} {field : Value}
      (lookup : fields[index]? = .some field)
      : Step'
          (.field
            (.val
              (.indirection
                (.noMutableFields { tag := 0, contents := .values fields })))
            index)
          (.val field)
  | function {body}
      : Step'
          (.function body)
          (.val
            (.indirection
              (.noMutableFields { tag := 247, contents := .closure body })))
  | letBinding {bound bound'}
      (step : Step' bound bound') {body}
      : Step' (.letBinding bound body) (.letBinding bound' body)
  | letBindingValue {bound body}
      : Step' (.letBinding (.val bound) body) (body.substitute bound)
  | makeBlock {expr block}
      (saturated : Primitive.makeBlock.saturated expr = .some block)
      : Step' expr (.val (.indirection (.noMutableFields block)))
  | physicalEqualityImmediates {lhs rhs : BitVec 63}
      : Step'
          (.apply
            (.apply
              (.primitive .physicalEquality)
              (.val (.immediate { bitsAboveLsb := lhs })))
            (.val (.immediate { bitsAboveLsb := rhs })))
          (.val (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 }))
  | camlEqualImmediates {lhs rhs : BitVec 63}
      : Step'
          (.apply
            (.apply
              (.primitive (.cCall "caml_equal"))
              (.val (.immediate { bitsAboveLsb := lhs })))
            (.val (.immediate { bitsAboveLsb := rhs })))
          (.val (.immediate { bitsAboveLsb := if lhs = rhs then 1 else 0 }))
  | modulo {lhs rhs : BitVec 63}
      (nonzero : rhs ≠ 0)
      : Step'
          (.scalarOperation
            (.binary .int (.integral (.modulo true .signed))
              (.val (.immediate { bitsAboveLsb := lhs }))
              (.val (.immediate { bitsAboveLsb := rhs }))))
          (.val (.immediate { bitsAboveLsb := lhs.srem rhs }))
  | switchScrutinee {scrutinee scrutinee'}
      (step : Step' scrutinee scrutinee')
      {nImmediates nBlocks immediates blocks failAction}
      : Step'
          (.switch scrutinee nImmediates nBlocks immediates blocks failAction)
          (.switch scrutinee' nImmediates nBlocks immediates blocks failAction)
  | switchImmediate {scrutinee : BitVec 63} {immediates case}
      (found :
        immediates.find? (·.immediate.bitsAboveLsb = scrutinee) = .some case)
      {nImmediates nBlocks blocks failAction}
      : Step'
          (.switch
            (.val (.immediate { bitsAboveLsb := scrutinee }))
            nImmediates nBlocks immediates blocks failAction)
          case.body

@[grind ., simp]
theorem Step'.valuesCan'tStep {v e}
    : ¬ Step' (.val v) e :=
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

theorem Step'.unsaturatedCan'tStep {expr expr'} (step : Step' expr expr')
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

theorem Step'.onlyMakeBlock {expr block expr'}
    (saturated : Primitive.makeBlock.saturated expr = .some block)
    (step : Step' expr expr')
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

theorem Step'.diamond {e e₁ e₂} (step₁ : Step' e e₁) (step₂ : Step' e e₂)
    : e₁ = e₂ ∨ ∃ e₃, Step' e₁ e₃ ∧ Step' e₂ e₃ := by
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
      exact .inl (Step'.onlyMakeBlock saturated (.applyArg step₁))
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
      exact .inl (Step'.onlyMakeBlock saturated (.applyFunc step₁))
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
  | makeBlock saturated => exact .inl (Step'.onlyMakeBlock saturated step₂).symm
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

theorem Step'.strip {e v} (reduction : Reduce Step' e v) {e'} (step : Step' e e')
    : Reduce Step' e' v := by
  induction reduction generalizing e' with
  | alreadyReduced => contradiction
  | step step₁ reduction ih =>
    match step₁.diamond step with
    | .inl same => exact same ▸ reduction
    | .inr ⟨_, joined₁, joined₂⟩ => exact .step joined₂ (ih joined₁)

instance referenceStepRelationIsValid : StepRelation Step' where
  deterministic {e v} r {v'} r' := by
    induction r generalizing v' with
    | alreadyReduced =>
      cases r' with
      | alreadyReduced => rfl
      | step step reduce => contradiction
    | step step _ ih => exact ih (step.strip r')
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
def _root_.Oxbow.Model.Expr.reduce? : Expr → ExceptT Expr Option Value
  | .apply func arg => do
    let funcVal ← func.reduce?
    let argVal ← arg.reduce?
    match funcVal with
    | .indirection
        (.noMutableFields { tag := 247, contents := .closure body }) =>
      let bodyMaybeNoLongerVal := body.substitute argVal
      bodyMaybeNoLongerVal.reduce?
    | _ => throw (.apply (.val funcVal) (.val argVal))
  | .val v => pure v
  | e => throw e
partial_fixpoint

theorem reduceRefinesReduction {e v}
    (reduced : e.reduce? = .some (.ok v))
    {Step : _} [S : StepRelation Step]
    : Reduce Step e v := by
  refine
    Expr.reduce?.fixpoint_induct
      (motive := fun f => ∀ {e v},
        (reduced : (f e).run = .some (.ok v)) →
        Reduce Step e v)
      (Lean.Order.admissible_pi_apply _ (fun e =>
        Lean.Order.admissible_pi _ (fun v =>
          Lean.Order.Option.admissible_eq_some _ (Except.ok v))))
      (fun recur ih e' v' reduced => ?_)
      reduced
  simp [ExceptT.run] at *
  split at reduced
  next func arg =>
    simp only [bind, ExceptT.bind, Option.bind, ExceptT.mk] at reduced
    rcases hf : recur func with _ | (_ | funcVal) <;>
      simp [hf, ExceptT.bindCont] at reduced
    rcases ha : recur arg with _ | (_ | argVal) <;>
      simp [ha, ExceptT.bindCont] at reduced
    split at reduced
    · have rf := ih hf; clear hf
      have ra := ih ha; clear ha
      specialize ih reduced
      /- CR-someday wsturgeon: use congruence to make this nicer -/
      generalize E : Value.indirection _ = i at rf
      induction rf with subst E
      | alreadyReduced =>
        induction ra with
        | alreadyReduced => exact .step S.applyValues ih
        | step step _ ihArg => exact .step (S.applyArg step) (ihArg ih reduced)
      | step step _ ihFunc => exact .step (S.applyFunc step) (ihFunc rfl)
    · cases Option.some.inj reduced
  next =>
    have h := Option.some.inj reduced
    cases h
    exact .alreadyReduced
  next =>
    cases Option.some.inj reduced
  /-
  induction e using noOtherMotives generalizing v Step with try trivial
  | val alreadyValue ihValue =>
    simp at reduced
    subst reduced
    exact Reduce.alreadyReduced
  -/

end Oxbow.Reduction
