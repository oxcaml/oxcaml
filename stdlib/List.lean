import extracted_oxcaml_stdlib__List
import Oxbow.SemanticTypes
open Oxbow.SemanticTypes
open Oxbow.Model
open Oxbow.Reduction

@[simp]
abbrev lengthMapLaw : ModuleItemAbsentAtRuntime SemanticTypeConstructor :=
  .law
    { params := [.constr (.predef .list) [.var 1], .arrow (.var 1) (.var 0)]
    , assumptions := []
    , conclusion :=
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
              (.var 71)
              (.apply
                (.apply
                  (.var 51)
                  (.var 0))
                (.var 1))))
          (.apply
            (.var 71)
            (.var 1))
    }

/- CR-soon wsturgeon:
   during extraction, give each top-level definition its own corresponding
   top-level definition of the same name, so we don't just dump these in some
   arbitrary and unreadable order, and they all get names outside the semantics
-/
abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  .signature
    (absent := [
      .typeDecl (.mk 1 (.manifest (.constr (.predef .list) [.var 0]))),
      /- length_map -/
      lengthMapLaw,
    ])
    (present := [
      /- length -/
      .val (.poly (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .int) []))),
      /- compare_lengths -/
      .val
        (.poly
          (.poly
            (.arrow (.constr (.predef .list) [.var 0])
              (.arrow (.constr (.predef .list) [.var 1]) (.constr (.predef .int) []))))),
      /- compare_length_with -/
      .val
        (.poly
          (.arrow (.constr (.predef .list) [.var 0])
            (.arrow (.constr (.predef .int) []) (.constr (.predef .int) [])))),
      /- is_empty -/
      .val (.poly (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .bool) []))),
      /- cons -/
      .val (.poly (.arrow (.var 0) (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- singleton -/
      .val (.poly (.arrow (.var 0) (.constr (.predef .list) [.var 0]))),
      /- hd -/
      .val (.poly (.arrow (.constr (.predef .list) [.var 0]) (.var 0))),
      /- tl -/
      .val (.poly (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0]))),
      /- nth -/
      .val (.poly (.arrow (.constr (.predef .list) [.var 0]) (.arrow (.constr (.predef .int) []) (.var 0)))),
      /- nth_opt -/
      .val
        (.poly
          (.arrow (.constr (.predef .list) [.var 0])
            (.arrow (.constr (.predef .int) []) (.constr (.predef .option) [.var 0])))),
      /- rev -/
      .val (.poly (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0]))),
      /- init -/
      .val
        (.poly
          (.arrow (.constr (.predef .int) [])
            (.arrow (.arrow (.constr (.predef .int) []) (.var 0)) (.constr (.predef .list) [.var 0])))),
      /- append -/
      .val
        (.poly
          (.arrow (.constr (.predef .list) [.var 0])
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- rev_append -/
      .val
        (.poly
          (.arrow (.constr (.predef .list) [.var 0])
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- concat -/
      .val
        (.poly
          (.arrow (.constr (.predef .list) [.constr (.predef .list) [.var 0]]) (.constr (.predef .list) [.var 0]))),
      /- flatten -/
      .val
        (.poly
          (.arrow (.constr (.predef .list) [.constr (.predef .list) [.var 0]]) (.constr (.predef .list) [.var 0]))),
      /- equal -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.arrow (.var 0) (.constr (.predef .bool) [])))
            (.arrow (.constr (.predef .list) [.var 0])
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .bool) []))))),
      /- compare -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.arrow (.var 0) (.constr (.predef .int) [])))
            (.arrow (.constr (.predef .list) [.var 0])
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .int) []))))),
      /- iter -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .unit) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .unit) [])))),
      /- iteri -/
      .val
        (.poly
          (.arrow (.arrow (.constr (.predef .int) []) (.arrow (.var 0) (.constr (.predef .unit) [])))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .unit) [])))),
      /- map -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.var 1))
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 1]))))),
      /- mapi -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.constr (.predef .int) []) (.arrow (.var 0) (.var 1)))
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 1]))))),
      /- rev_map -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.var 1))
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 1]))))),
      /- filter_map -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.constr (.predef .option) [.var 1]))
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 1]))))),
      /- concat_map -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.constr (.predef .list) [.var 1]))
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 1]))))),
      /- fold_left_map -/
      .val
        (.poly
          (.poly
            (.poly
              (.arrow (.arrow (.var 0) (.arrow (.var 1) (.product [.var 0, .var 2])))
                (.arrow (.var 0)
                  (.arrow (.constr (.predef .list) [.var 1])
                    (.product [.var 0, .constr (.predef .list) [.var 2]]))))))),
      /- fold_left -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.arrow (.var 1) (.var 0)))
              (.arrow (.var 0) (.arrow (.constr (.predef .list) [.var 1]) (.var 0)))))),
      /- fold_right -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.arrow (.var 1) (.var 1)))
              (.arrow (.constr (.predef .list) [.var 0]) (.arrow (.var 1) (.var 1)))))),
      /- iter2 -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.arrow (.var 1) (.constr (.predef .unit) [])))
              (.arrow (.constr (.predef .list) [.var 0])
                (.arrow (.constr (.predef .list) [.var 1]) (.constr (.predef .unit) [])))))),
      /- map2 -/
      .val
        (.poly
          (.poly
            (.poly
              (.arrow (.arrow (.var 0) (.arrow (.var 1) (.var 2)))
                (.arrow (.constr (.predef .list) [.var 0])
                  (.arrow (.constr (.predef .list) [.var 1]) (.constr (.predef .list) [.var 2]))))))),
      /- rev_map2 -/
      .val
        (.poly
          (.poly
            (.poly
              (.arrow (.arrow (.var 0) (.arrow (.var 1) (.var 2)))
                (.arrow (.constr (.predef .list) [.var 0])
                  (.arrow (.constr (.predef .list) [.var 1]) (.constr (.predef .list) [.var 2]))))))),
      /- fold_left2 -/
      .val
        (.poly
          (.poly
            (.poly
              (.arrow (.arrow (.var 0) (.arrow (.var 1) (.arrow (.var 2) (.var 0))))
                (.arrow (.var 0)
                  (.arrow (.constr (.predef .list) [.var 1])
                    (.arrow (.constr (.predef .list) [.var 2]) (.var 0)))))))),
      /- fold_right2 -/
      .val
        (.poly
          (.poly
            (.poly
              (.arrow (.arrow (.var 0) (.arrow (.var 1) (.arrow (.var 2) (.var 2))))
                (.arrow (.constr (.predef .list) [.var 0])
                  (.arrow (.constr (.predef .list) [.var 1]) (.arrow (.var 2) (.var 2)))))))),
      /- for_all -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .bool) [])))),
      /- exists -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .bool) [])))),
      /- for_all2 -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.arrow (.var 1) (.constr (.predef .bool) [])))
              (.arrow (.constr (.predef .list) [.var 0])
                (.arrow (.constr (.predef .list) [.var 1]) (.constr (.predef .bool) [])))))),
      /- exists2 -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.arrow (.var 1) (.constr (.predef .bool) [])))
              (.arrow (.constr (.predef .list) [.var 0])
                (.arrow (.constr (.predef .list) [.var 1]) (.constr (.predef .bool) [])))))),
      /- mem -/
      .val (.poly (.arrow (.var 0) (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .bool) [])))),
      /- memq -/
      .val (.poly (.arrow (.var 0) (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .bool) [])))),
      /- find -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.var 0)))),
      /- find_opt -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .option) [.var 0])))),
      /- find_index -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .option) [.constr (.predef .int) []])))),
      /- find_map -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.var 0) (.constr (.predef .option) [.var 1]))
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .option) [.var 1]))))),
      /- find_mapi -/
      .val
        (.poly
          (.poly
            (.arrow (.arrow (.constr (.predef .int) []) (.arrow (.var 0) (.constr (.predef .option) [.var 1])))
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .option) [.var 1]))))),
      /- filter -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- find_all -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- filteri -/
      .val
        (.poly
          (.arrow (.arrow (.constr (.predef .int) []) (.arrow (.var 0) (.constr (.predef .bool) [])))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- take -/
      .val
        (.poly
          (.arrow (.constr (.predef .int) [])
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- drop -/
      .val
        (.poly
          (.arrow (.constr (.predef .int) [])
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- take_while -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- drop_while -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- partition -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.constr (.predef .bool) []))
            (.arrow (.constr (.predef .list) [.var 0])
              (.product [.constr (.predef .list) [.var 0], .constr (.predef .list) [.var 0]])))),
      /- partition_map -/
      .val
        (.poly
          (.poly
            (.poly
              (.arrow (.arrow (.var 0) (.constr (.inModule (.compilationUnit "Stdlib__Either") 0) [.var 1, .var 2]))
                (.arrow (.constr (.predef .list) [.var 0])
                  (.product [.constr (.predef .list) [.var 1], .constr (.predef .list) [.var 2]])))))),
      /- assoc -/
      .val (.poly (.poly (.arrow (.var 0) (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]]) (.var 1))))),
      /- assoc_opt -/
      .val
        (.poly
          (.poly
            (.arrow (.var 0)
              (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]]) (.constr (.predef .option) [.var 1]))))),
      /- assq -/
      .val (.poly (.poly (.arrow (.var 0) (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]]) (.var 1))))),
      /- assq_opt -/
      .val
        (.poly
          (.poly
            (.arrow (.var 0)
              (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]]) (.constr (.predef .option) [.var 1]))))),
      /- mem_assoc -/
      .val
        (.poly
          (.poly
            (.arrow (.var 0) (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]]) (.constr (.predef .bool) []))))),
      /- mem_assq -/
      .val
        (.poly
          (.poly
            (.arrow (.var 0) (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]]) (.constr (.predef .bool) []))))),
      /- remove_assoc -/
      .val
        (.poly
          (.poly
            (.arrow (.var 0)
              (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]])
                (.constr (.predef .list) [.product [.var 0, .var 1]]))))),
      /- remove_assq -/
      .val
        (.poly
          (.poly
            (.arrow (.var 0)
              (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]])
                (.constr (.predef .list) [.product [.var 0, .var 1]]))))),
      /- split -/
      .val
        (.poly
          (.poly
            (.arrow (.constr (.predef .list) [.product [.var 0, .var 1]])
              (.product [.constr (.predef .list) [.var 0], .constr (.predef .list) [.var 1]])))),
      /- combine -/
      .val
        (.poly
          (.poly
            (.arrow (.constr (.predef .list) [.var 0])
              (.arrow (.constr (.predef .list) [.var 1]) (.constr (.predef .list) [.product [.var 0, .var 1]]))))),
      /- sort -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.arrow (.var 0) (.constr (.predef .int) [])))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- stable_sort -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.arrow (.var 0) (.constr (.predef .int) [])))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- fast_sort -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.arrow (.var 0) (.constr (.predef .int) [])))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- sort_uniq -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.arrow (.var 0) (.constr (.predef .int) [])))
            (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0])))),
      /- merge -/
      .val
        (.poly
          (.arrow (.arrow (.var 0) (.arrow (.var 0) (.constr (.predef .int) [])))
            (.arrow (.constr (.predef .list) [.var 0])
              (.arrow (.constr (.predef .list) [.var 0]) (.constr (.predef .list) [.var 0]))))),
      /- to_seq -/
      .val
        (.poly
          (.arrow (.constr (.predef .list) [.var 0]) (.constr (.inModule (.compilationUnit "Stdlib__Seq") 0) [.var 0]))),
      /- of_seq -/
      .val
        (.poly
          (.arrow (.constr (.inModule (.compilationUnit "Stdlib__Seq") 0) [.var 0]) (.constr (.predef .list) [.var 0]))),
    ])

example
    : refinedInterface.validWrtExtraction
        Oxbow.Extracted.Stdlib__List.interface := by simp

namespace Oxbow.Stdlib.List

def lengthAuxInner : Expr :=
  .function
    (.switch (.var 0) 2 0 [⟨⟨0⟩, .var 1⟩] []
      (.some
        (.apply
          (.apply (.var 2)
            (.scalarOperation (.binary .int (.integral .add) (.var 1) (.imm 1))))
          (.field (.var 0) 1))))

def lengthAux : Expr := .letRec [.function lengthAuxInner] (.function lengthAuxInner)

def lengthAuxClosure : Value := .closure (lengthAuxInner.substituteExpr lengthAux 1)

theorem lengthAux.steps {Step} [S : StepRelation Step]
    : Steps Step lengthAux (.val lengthAuxClosure) :=
  .trans S.letRec (.trans S.function .rfl)

theorem lengthAux.reduces {Step} [S : StepRelation Step] {list length}
    (isList : list.IsListOfLength length) (accumulator : BitVec 63)
    : Reduce Step
        (.apply (.apply lengthAux (.val (.immediate ⟨accumulator⟩))) (.val list))
        (.immediate ⟨accumulator + BitVec.ofNat 63 length⟩) := by
  induction isList generalizing accumulator with
  | nil =>
    apply Reduce.afterSteps (Steps.applyFunc (Steps.applyFunc lengthAux.steps))
    apply Reduce.step (S.applyFunc S.applyValues)
    apply Reduce.step (S.applyFunc S.function)
    apply Reduce.step S.applyValues
    apply Reduce.step (S.switchValue rfl)
    simp
    exact .alreadyReduced
  | @cons head tail length isList reduces =>
    apply Reduce.afterSteps (Steps.applyFunc (Steps.applyFunc lengthAux.steps))
    apply Reduce.step (S.applyFunc S.applyValues)
    apply Reduce.step (S.applyFunc S.function)
    apply Reduce.step S.applyValues
    apply Reduce.step (S.switchValue rfl)
    apply Reduce.step (S.applyFunc (S.applyArg (S.binaryValues rfl)))
    apply Reduce.step (S.applyArg (S.fieldValues rfl))
    have shifted :
        accumulator + BitVec.ofNat 63 (length + 1) =
          accumulator + BitVec.ofNat 63 1 + BitVec.ofNat 63 length := by
      rw [BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm]
    rw [shifted]
    exact reduces _

def lengthClosure : Value := .closure (.apply (.apply lengthAux (.imm 0)) (.var 0))

theorem lengthClosure.reduces {Step} [S : StepRelation Step] {list length}
    (isList : list.IsListOfLength length)
    : Reduce Step
        (.apply (.val lengthClosure) (.val list))
        (.immediate ⟨BitVec.ofNat 63 length⟩) := by
  apply Reduce.step S.applyValues
  have reduces := lengthAux.reduces (Step := Step) isList (BitVec.ofNat 63 0)
  have zero : BitVec.ofNat 63 0 + BitVec.ofNat 63 length = BitVec.ofNat 63 length :=
    BitVec.zero_add _
  rw [zero] at reduces
  exact reduces

def mapInner : Expr :=
  .function
    (.switch (.var 0) 2 0 [⟨⟨0⟩, .imm 0⟩] []
      (.some
        (.letBinding (.field (.var 0) 1)
          (.letBinding (.field (.var 1) 0)
            (.switch (.var 1) 2 0
              [⟨⟨0⟩, .letBinding (.apply (.var 3) (.var 0)) (.cons (.var 0) (.imm 0))⟩]
              []
              (.some
                (.letBinding (.apply (.var 3) (.var 0))
                  (.letBinding (.apply (.var 4) (.field (.var 2) 0))
                    (.cons (.var 1)
                      (.cons (.var 0)
                        (.apply (.apply (.var 6) (.var 5)) (.field (.var 3) 1))))))))))))

def map : Expr := .letRec [.function mapInner] (.function mapInner)

def mapClosure : Value := .closure (mapInner.substituteExpr map 1)

theorem map.steps {Step} [S : StepRelation Step]
    : Steps Step map (.val mapClosure) :=
  .trans S.letRec (.trans S.function .rfl)

theorem mapClosure.reduces {Step} [S : StepRelation Step]
    {domain codomain : PER Value} {f}
    (fRelated : (@PER.closure Step S domain codomain).eq f f) {list length}
    (isList : list.IsListOfLength length) (related : (PER.list domain).eq list list)
    : ∃ mapped,
        mapped.IsListOfLength length ∧
        Reduce Step (.apply (.apply (.val mapClosure) (.val f)) (.val list)) mapped := by
  induction length using Nat.strongRecOn generalizing list with
  | ind length mapsShorterLists =>
  cases isList with
  | nil =>
    refine ⟨.immediate ⟨0⟩, .nil, ?_⟩
    apply Reduce.step (S.applyFunc S.applyValues)
    apply Reduce.step (S.applyFunc S.function)
    apply Reduce.step S.applyValues
    apply Reduce.step (S.switchValue rfl)
    exact .alreadyReduced
  | @cons head₁ tail₁ length₁ tail₁IsList =>
    cases related with | cons head₁Related tail₁Related =>
    obtain ⟨result₁, applied₁⟩ := PER.closure.applies fRelated head₁Related
    cases tail₁IsList with
    | nil =>
      refine ⟨.tagZeroImmutableBlock [result₁, .immediate ⟨0⟩], .cons .nil, ?_⟩
      apply Reduce.step (S.applyFunc S.applyValues)
      apply Reduce.step (S.applyFunc S.function)
      apply Reduce.step S.applyValues
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      apply Reduce.step S.letBindingValue
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      apply Reduce.step S.letBindingValue
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps applied₁))
      apply Reduce.step S.letBindingValue
      apply Reduce.step (S.makeBlock rfl)
      exact .alreadyReduced
    | @cons head₂ tail₂ length₂ tail₂IsList =>
      cases tail₁Related with | cons head₂Related tail₂Related =>
      obtain ⟨result₂, applied₂⟩ := PER.closure.applies fRelated head₂Related
      obtain ⟨mapped₂, mapped₂IsList, recursive⟩ :=
        mapsShorterLists length₂ (by omega) tail₂IsList tail₂Related
      refine ⟨.tagZeroImmutableBlock [result₁, .tagZeroImmutableBlock [result₂, mapped₂]], .cons (.cons mapped₂IsList), ?_⟩
      apply Reduce.step (S.applyFunc S.applyValues)
      apply Reduce.step (S.applyFunc S.function)
      apply Reduce.step S.applyValues
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      apply Reduce.step S.letBindingValue
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      apply Reduce.step S.letBindingValue
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps applied₁))
      apply Reduce.step S.letBindingValue
      apply Reduce.step (S.letBinding (S.applyArg (S.fieldValues rfl)))
      apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps applied₂))
      apply Reduce.step S.letBindingValue
      apply Reduce.afterSteps
        (Steps.applyArg (Steps.applyArg (Steps.applyFunc (Steps.applyFunc map.steps))))
      apply Reduce.step (S.applyArg (S.applyArg (S.applyArg (S.fieldValues rfl))))
      apply Reduce.afterSteps (Steps.applyArg (Steps.applyArg (Reduce.toSteps recursive)))
      apply Reduce.step (S.applyArg (S.makeBlock rfl))
      apply Reduce.step (S.makeBlock rfl)
      exact .alreadyReduced

def equality : Expr :=
  .function
    (.function (.apply (.apply (.primitive (.cCall "caml_equal")) (.var 1)) (.var 0)))

def lengthMapWithIndices (f list : Value) : Expr :=
  .apply
    (.apply equality
      (.apply (.var 69) (.apply (.apply (.var 49) (.val f)) (.val list))))
    (.apply (.var 69) (.val list))

def lengthMapWithFields (f list : Value) : Expr :=
  .apply
    (.apply equality
      (.apply (.val lengthClosure)
        (.apply (.apply (.val mapClosure) (.val f)) (.val list))))
    (.apply (.val lengthClosure) (.val list))

theorem lengthMap.holds {Step} [S : StepRelation Step]
    {domain codomain : PER Value} {f list}
    (fRelated : (@PER.closure Step S domain codomain).eq f f)
    (listRelated : (PER.list domain).eq list list)
    : Reduce Step (lengthMapWithFields f list) (.immediate ⟨1⟩) := by
  obtain ⟨length, isList⟩ := PER.OxCamlList.isList listRelated
  obtain ⟨mapped, mappedIsList, mapReduces⟩ :=
    mapClosure.reduces fRelated isList listRelated
  apply Reduce.afterSteps
    (Steps.applyFunc (Steps.applyArg (Steps.applyArg (Reduce.toSteps mapReduces))))
  apply Reduce.afterSteps
    (Steps.applyFunc (Steps.applyArg (Reduce.toSteps (lengthClosure.reduces mappedIsList))))
  apply Reduce.step (S.applyFunc (S.applyFunc S.function))
  apply Reduce.step (S.applyFunc S.applyValues)
  apply Reduce.step (S.applyFunc S.function)
  apply Reduce.afterSteps (Steps.applyArg (Reduce.toSteps (lengthClosure.reduces isList)))
  apply Reduce.step S.applyValues
  apply Reduce.step S.camlEqualImmediates
  simp
  exact .alreadyReduced

end Oxbow.Stdlib.List

open Oxbow.Stdlib.List

example
    : Oxbow.Extracted.Stdlib__List.implementation.wellTyped
        refinedInterface
        Oxbow.Extracted.Stdlib__List.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  cases signaturesRefineDependencies with | @cons camlinternalFormatBasicsSig _ camlinternalFormatBasicsValid _ _ signaturesRefineDependencies =>
  obtain ⟨_, camlinternalFormatBasicsSig⟩ := camlinternalFormatBasicsSig
  obtain ⟨⟨⟩, -⟩ := camlinternalFormatBasicsValid
  cases signaturesRefineDependencies with | @cons stdlibSig _ stdlibValid _ _ signaturesRefineDependencies =>
  obtain ⟨_, stdlibSig⟩ := stdlibSig
  obtain ⟨⟨⟩, stdlibValid⟩ := stdlibValid
  iterate 9
    cases signaturesRefineDependencies
    rename_i sig _ valid signaturesRefineDependencies
    obtain ⟨_, sig⟩ := sig
    obtain ⟨⟨⟩, -⟩ := valid
  obtain ⟨⟩ := signaturesRefineDependencies
  cases dependenciesInhabitTheirSignatures with | @cons _ camlinternalFormatBasics₁ camlinternalFormatBasics₂ camlinternalFormatBasicsRelated _ _ _ dependenciesInhabitTheirSignatures =>
  obtain ⟨_, camlinternalFormatBasics₁⟩ := camlinternalFormatBasics₁
  obtain ⟨_, camlinternalFormatBasics₂⟩ := camlinternalFormatBasics₂
  obtain ⟨⟨⟩, ⟨⟩, -⟩ := camlinternalFormatBasicsRelated
  cases dependenciesInhabitTheirSignatures with | @cons _ stdlib₁ stdlib₂ stdlibRelated _ _ _ dependenciesInhabitTheirSignatures =>
  obtain ⟨_, stdlib₁⟩ := stdlib₁
  obtain ⟨_, stdlib₂⟩ := stdlib₂
  obtain ⟨⟨⟩, ⟨⟩, stdlibRelated⟩ := stdlibRelated
  iterate 9
    cases dependenciesInhabitTheirSignatures
    rename_i dependency₁ dependency₂ _ _ related dependenciesInhabitTheirSignatures
    obtain ⟨_, dependency₁⟩ := dependency₁
    obtain ⟨_, dependency₂⟩ := dependency₂
    obtain ⟨⟨⟩, ⟨⟩, -⟩ := related
  obtain ⟨⟩ := dependenciesInhabitTheirSignatures
  cases stdlibSig with simp at stdlibValid | signature stdlibAbsent stdlibPresent =>
  obtain ⟨-, stdlibPresentValid⟩ := stdlibValid
  have stdlibLength := congrArg List.length stdlibPresentValid
  simp only [List.length_map, List.length_cons, List.length_nil, Nat.reduceAdd] at stdlibLength
  obtain ⟨stdlibFields₁, stdlibFields₂, ⟨⟩, ⟨⟩, stdlibLength₁, stdlibLength₂⟩ :=
    ModuleType.structuralRelationInScope!.moduleBlock stdlibRelated
  rw [stdlibLength] at stdlibLength₁ stdlibLength₂
  clear stdlibRelated stdlibPresentValid stdlibLength
  iterate 37
    cases stdlibFields₁ with
    | nil => simp at stdlibLength₁
    | cons _ stdlibFields₁ => ?_
  iterate 37
    cases stdlibFields₂ with
    | nil => simp at stdlibLength₂
    | cons _ stdlibFields₂ => ?_
  rw [ModuleType.structuralRelation!, refinedInterface, ModuleType.structuralRelationInScope!]
  simp only [List.foldr, ModuleItemAbsentAtRuntime.structuralRelationInScope!]
  have value₁ := Reduce.withFuel reduction₁ (fuel := 1000) (by unfold Expr.reduceToValueWithFuel!; rfl)
  have value₂ := Reduce.withFuel reduction₂ (fuel := 1000) (by unfold Expr.reduceToValueWithFuel!; rfl)
  clear reduction₁ reduction₂
  refine ⟨sorry, ?_, ?_⟩
  · simp [-Value.valuesInBlock?]
    have computed :
        v₁.valuesInBlock?.map
            (fun fields f list =>
              List.foldr (fun replacement => Expr.substitute replacement)
                (lengthMapWithIndices f list) fields) =
          some lengthMapWithFields := by
      rw [value₁]; unfold Expr.reduceToValueWithFuel!; rfl
    split
    next fields computedFields =>
      intro typeVariables list listRelated f fRelated
      rw [computedFields] at computed
      exact
        (congrArg (Reduce Step · (.immediate ⟨1⟩))
          (congrFun (congrFun (Option.some.inj computed) f) list)).mpr
          (lengthMap.holds fRelated listRelated)
    next computedNothing =>
      rw [computedNothing] at computed
      cases computed
  · simp [-Value.valuesInBlock?]
    have computed :
        v₂.valuesInBlock?.map
            (fun fields f list =>
              List.foldr (fun replacement => Expr.substitute replacement)
                (lengthMapWithIndices f list) fields) =
          some lengthMapWithFields := by
      rw [value₂]; unfold Expr.reduceToValueWithFuel!; rfl
    split
    next fields computedFields =>
      intro typeVariables list listRelated f fRelated
      rw [computedFields] at computed
      exact
        (congrArg (Reduce Step · (.immediate ⟨1⟩))
          (congrFun (congrFun (Option.some.inj computed) f) list)).mpr
          (lengthMap.holds fRelated listRelated)
    next computedNothing =>
      rw [computedNothing] at computed
      cases computed
