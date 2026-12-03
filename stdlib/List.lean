import extracted_oxcaml_stdlib__List
import Oxbow.SemanticTypes
open Oxbow.SemanticTypes
open Oxbow.Model
open Oxbow.Reduction

open Oxbow.Extracted.Stdlib__List.Interface in
abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  .signature
    (absent := [Type.t, Law.length_map])
    (present := [
      Val.length,
      Val.compare_lengths,
      Val.compare_length_with,
      Val.is_empty,
      Val.cons,
      Val.singleton,
      Val.hd,
      Val.tl,
      Val.nth,
      Val.nth_opt,
      Val.rev,
      Val.init,
      Val.append,
      Val.rev_append,
      Val.concat,
      Val.flatten,
      Val.equal,
      Val.compare,
      Val.iter,
      Val.iteri,
      Val.map,
      Val.mapi,
      Val.rev_map,
      Val.filter_map,
      Val.concat_map,
      Val.fold_left_map,
      Val.fold_left,
      Val.fold_right,
      Val.iter2,
      Val.map2,
      Val.rev_map2,
      Val.fold_left2,
      Val.fold_right2,
      Val.for_all,
      Val.«exists»,
      Val.for_all2,
      Val.exists2,
      Val.mem,
      Val.memq,
      Val.find,
      Val.find_opt,
      Val.find_index,
      Val.find_map,
      Val.find_mapi,
      Val.filter,
      Val.find_all,
      Val.filteri,
      Val.take,
      Val.drop,
      Val.take_while,
      Val.drop_while,
      Val.partition,
      Val.partition_map,
      Val.assoc,
      Val.assoc_opt,
      Val.assq,
      Val.assq_opt,
      Val.mem_assoc,
      Val.mem_assq,
      Val.remove_assoc,
      Val.remove_assq,
      Val.split,
      Val.combine,
      Val.sort,
      Val.stable_sort,
      Val.fast_sort,
      Val.sort_uniq,
      Val.merge,
      Val.to_seq,
      Val.of_seq,
    ])

example
    : refinedInterface.validWrtExtraction
        Oxbow.Extracted.Stdlib__List.interface := by simp

namespace Oxbow.Stdlib.List

abbrev immediateLayout : Layout :=
  .value { nonNull := .immediate, nullability := .nonNull }

abbrev generalValueLayout : Layout :=
  .value { nonNull := .generalValue, nullability := .nonNull }

abbrev nullableGeneralValueLayout : Layout :=
  .value { nonNull := .generalValue, nullability := .nullable }

abbrev listLayout : Layout :=
  .value
    { nonNull :=
        .variant
          (blockCtorKinds := [
            { tag := 0
            , shape := .uniform [
                { nonNull := .generalValue, nullability := .nullable },
                { nonNull :=
                    .variant
                      (blockCtorKinds := [
                        { tag := 0
                        , shape := .uniform [
                            { nonNull := .generalValue, nullability := .nullable },
                            { nonNull := .generalValue, nullability := .nonNull }]
                        }])
                      (immediates := [⟨0⟩])
                , nullability := .nonNull }]
            }])
          (immediates := [⟨0⟩])
    , nullability := .nonNull }

theorem _root_.Oxbow.SemanticTypes.PER.RespectsLayout.nullable {per : PER Value}
    (respectsLayout : per.RespectsLayout generalValueLayout)
    : per.RespectsLayout nullableGeneralValueLayout := fun related =>
  match respectsLayout related with
  | .value (.nonNull representable) => .value (.nonNull representable)

inductive IsListOfGeneralValues : Nat → Value → Prop where
  | nil : IsListOfGeneralValues 0 (.immediate ⟨0⟩)
  | cons {head tail : Value} {length : Nat}
      (headIsGeneralValue : nullableGeneralValueLayout.CanRepresent head)
      (isList : IsListOfGeneralValues length tail)
      : IsListOfGeneralValues length.succ (.tagZeroImmutableBlock [head, tail])

theorem IsListOfGeneralValues.generalValue {list length}
    (isList : IsListOfGeneralValues length list) {nullability}
    : (Layout.value { nonNull := .generalValue, nullability }).CanRepresent list := by
  cases isList with
  | nil => exact .value (.nonNull .generalValueImmediate)
  | cons => exact .value (.nonNull .generalValueBlock)

theorem IsListOfGeneralValues.listLayout {list length}
    (isList : IsListOfGeneralValues length list)
    : listLayout.CanRepresent list := by
  cases isList with
  | nil => decide
  | @cons _ tail _ headIsGeneralValue tailIsList =>
    cases headIsGeneralValue with | value headIsGeneralValue =>
    have tailIsInnerList :
        ValueKind.CanRepresent
          { nonNull :=
              .variant
                [ { tag := 0
                  , shape := .uniform [
                      { nonNull := .generalValue, nullability := .nullable },
                      { nonNull := .generalValue, nullability := .nonNull }] } ]
                [⟨0⟩]
          , nullability := .nonNull }
          tail := by
      cases tailIsList with
      | nil => exact .nonNull (.variantImmediate (.head _))
      | cons tailHeadIsGeneralValue tailTailIsList =>
        cases tailHeadIsGeneralValue with | value tailHeadIsGeneralValue =>
        have tailTailIsGeneralValue := tailTailIsList.generalValue (nullability := .nonNull)
        cases tailTailIsGeneralValue with | value tailTailIsGeneralValue =>
        exact
          .nonNull
            (.variantBlock (.head _)
              (.representableTagAndShape
                (.uniform (.cons tailHeadIsGeneralValue (.cons tailTailIsGeneralValue .nil)))
                rfl))
    exact
      .value
        (.nonNull
          (.variantBlock (.head _)
            (.representableTagAndShape
              (.uniform (.cons headIsGeneralValue (.cons tailIsInnerList .nil)))
              rfl)))

theorem _root_.Oxbow.SemanticTypes.PER.OxCamlList.isListOfGeneralValues
    {element : PER Value}
    (elementIsGeneralValue : element.RespectsLayout nullableGeneralValueLayout)
    {lhs rhs} (related : PER.OxCamlList element lhs rhs)
    : ∃ length, IsListOfGeneralValues length lhs := by
  induction related with
  | nil => exact ⟨0, .nil⟩
  | cons headsRelated _ tail =>
    obtain ⟨length, isList⟩ := tail
    exact ⟨length + 1, .cons (elementIsGeneralValue headsRelated) isList⟩

theorem _root_.Oxbow.SemanticTypes.PER.closure.appliesWithinCodomain
    {Step} [S : StepRelation Step]
    {domain codomain : PER Value} {f argument}
    (fRelated : (@PER.closure Step S domain codomain).eq f f)
    (argumentRelated : domain.eq argument argument)
    : ∃ result,
        codomain.eq result result ∧
        Reduce Step (.apply (.val f) (.val argument)) result := by
  cases fRelated with
  | closure extensional =>
    cases extensional with
    | extensionality domainRespectsLayout totalAndAlwaysRelated =>
      obtain ⟨result₁, result₂, reduces, -, related⟩ :=
        totalAndAlwaysRelated argumentRelated
      exact
        ⟨ result₁
        , codomain.transitive related (codomain.symmetric related)
        , .step (S.applyValues (domainRespectsLayout argumentRelated)) reduces ⟩

theorem _root_.Oxbow.SemanticTypes.PER.Closure.generalValue {Step} [S : StepRelation Step]
    {domain codomain : PER Value} {f g}
    (fRelated : @PER.Closure Step S domain codomain f g)
    : generalValueLayout.CanRepresent f := by
  cases fRelated
  exact .value (.nonNull .generalValueBlock)

def lengthAuxInner : Expr :=
  .function listLayout
    (.switch (.var 0) 2 0 [⟨⟨0⟩, .var 1⟩] []
      (.some
        (.apply
          (.apply (.var 2)
            (.scalarOperation (.binary .int (.integral .add) (.var 1) (.imm 1))))
          (.field (.var 0) 1))))

def lengthAux : Expr :=
  .letRec
    [.function immediateLayout lengthAuxInner]
    (.function immediateLayout lengthAuxInner)

def lengthAuxClosure : Value :=
  .closure immediateLayout (lengthAuxInner.substituteExpr lengthAux 1)

theorem lengthAux.steps {Step} [S : StepRelation Step]
    : Steps Step lengthAux (.val lengthAuxClosure) :=
  .trans S.letRec (.trans S.function .rfl)

theorem lengthAux.reduces {Step} [S : StepRelation Step] {list length}
    (isList : IsListOfGeneralValues length list) (accumulator : BitVec 63)
    : Reduce Step
        (.apply (.apply lengthAux (.val (.immediate ⟨accumulator⟩))) (.val list))
        (.immediate ⟨accumulator + BitVec.ofNat 63 length⟩) := by
  induction isList generalizing accumulator with
  | nil =>
    rw [show accumulator + BitVec.ofNat 63 0 = accumulator from BitVec.add_zero _]
    exact Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl
  | @cons head tail length headIsGeneralValue tailIsList reduces =>
    apply Reduce.afterSteps (Steps.applyFunc (Steps.applyFunc lengthAux.steps))
    refine Reduce.step (S.applyFunc (S.applyValues (.value (.nonNull .immediate)))) ?_
    apply Reduce.step (S.applyFunc S.function)
    refine Reduce.step (S.applyValues (IsListOfGeneralValues.cons headIsGeneralValue tailIsList).listLayout) ?_
    apply Reduce.step (S.switchValue rfl)
    apply Reduce.step (S.applyFunc (S.applyArg (S.binaryValues rfl)))
    apply Reduce.step (S.applyArg (S.fieldValues rfl))
    have shifted :
        accumulator + BitVec.ofNat 63 (length + 1) =
          accumulator + BitVec.ofNat 63 1 + BitVec.ofNat 63 length := by
      rw [BitVec.add_assoc, ← BitVec.ofNat_add, Nat.add_comm]
    rw [shifted]
    exact reduces _

def lengthClosure : Value :=
  .closure listLayout (.apply (.apply lengthAux (.imm 0)) (.var 0))

theorem lengthClosure.reduces {Step} [S : StepRelation Step] {list length}
    (isList : IsListOfGeneralValues length list)
    : Reduce Step
        (.apply (.val lengthClosure) (.val list))
        (.immediate ⟨BitVec.ofNat 63 length⟩) := by
  refine Reduce.step (S.applyValues isList.listLayout) ?_
  have reduces := lengthAux.reduces (Step := Step) isList (BitVec.ofNat 63 0)
  have zero : BitVec.ofNat 63 0 + BitVec.ofNat 63 length = BitVec.ofNat 63 length :=
    BitVec.zero_add _
  rw [zero] at reduces
  exact reduces

def mapInner : Expr :=
  .function listLayout
    (.switch (.var 0) 2 0 [⟨⟨0⟩, .imm 0⟩] []
      (.some
        (.letBinding nullableGeneralValueLayout (.field (.var 0) 1)
          (.letBinding nullableGeneralValueLayout (.field (.var 1) 0)
            (.switch (.var 1) 2 0
              [⟨⟨0⟩,
                .letBinding nullableGeneralValueLayout (.apply (.var 3) (.var 0))
                  (.cons (.var 0) (.imm 0))⟩]
              []
              (.some
                (.letBinding nullableGeneralValueLayout (.apply (.var 3) (.var 0))
                  (.letBinding nullableGeneralValueLayout
                    (.apply (.var 4) (.field (.var 2) 0))
                    (.cons (.var 1)
                      (.cons (.var 0)
                        (.apply (.apply (.var 6) (.var 5)) (.field (.var 3) 1))))))))))))

def map : Expr :=
  .letRec
    [.function generalValueLayout mapInner]
    (.function generalValueLayout mapInner)

def mapClosure : Value :=
  .closure generalValueLayout (mapInner.substituteExpr map 1)

theorem map.steps {Step} [S : StepRelation Step]
    : Steps Step map (.val mapClosure) :=
  .trans S.letRec (.trans S.function .rfl)

theorem mapClosure.reduces {Step} [S : StepRelation Step]
    {domain codomain : PER Value}
    (codomainIsGeneralValue : codomain.RespectsLayout nullableGeneralValueLayout)
    {f} (fRelated : (@PER.closure Step S domain codomain).eq f f) {list length}
    (isList : IsListOfGeneralValues length list)
    (related : (PER.list domain).eq list list)
    : ∃ mapped,
        IsListOfGeneralValues length mapped ∧
        Reduce Step (.apply (.apply (.val mapClosure) (.val f)) (.val list)) mapped := by
  induction length using Nat.strongRecOn generalizing list with
  | ind length mapsShorterLists =>
  cases isList with
  | nil =>
    cases fRelated
    exact ⟨.immediate ⟨0⟩, .nil, Expr.reduceToValueWithFuel?.refinesReduction (fuel := 10) rfl⟩
  | @cons head₁ tail₁ length₁ head₁IsGeneralValue tail₁IsList =>
    have listIsList := IsListOfGeneralValues.cons head₁IsGeneralValue tail₁IsList
    cases related with | cons head₁Related tail₁Related =>
    obtain ⟨result₁, result₁Related, applied₁⟩ :=
      PER.closure.appliesWithinCodomain fRelated head₁Related
    have result₁IsGeneralValue := codomainIsGeneralValue result₁Related
    cases tail₁IsList with
    | nil =>
      refine
        ⟨ .tagZeroImmutableBlock [result₁, .immediate ⟨0⟩]
        , .cons result₁IsGeneralValue .nil
        , ?_ ⟩
      refine Reduce.step (S.applyFunc (S.applyValues fRelated.generalValue)) ?_
      apply Reduce.step (S.applyFunc S.function)
      refine Reduce.step (S.applyValues listIsList.listLayout) ?_
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      refine Reduce.step (S.letBindingValue (.value (.nonNull .generalValueImmediate))) ?_
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      refine Reduce.step (S.letBindingValue head₁IsGeneralValue) ?_
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps applied₁) _)
      refine Reduce.step (S.letBindingValue result₁IsGeneralValue) ?_
      apply Reduce.step (S.makeBlock rfl)
      exact .alreadyReduced
    | @cons head₂ tail₂ length₂ head₂IsGeneralValue tail₂IsList =>
      cases tail₁Related with | cons head₂Related tail₂Related =>
      obtain ⟨result₂, result₂Related, applied₂⟩ :=
        PER.closure.appliesWithinCodomain fRelated head₂Related
      have result₂IsGeneralValue := codomainIsGeneralValue result₂Related
      obtain ⟨mapped₂, mapped₂IsList, recursive⟩ :=
        mapsShorterLists length₂ (by omega) tail₂IsList tail₂Related
      refine
        ⟨ .tagZeroImmutableBlock [result₁, .tagZeroImmutableBlock [result₂, mapped₂]]
        , .cons result₁IsGeneralValue (.cons result₂IsGeneralValue mapped₂IsList)
        , ?_ ⟩
      refine Reduce.step (S.applyFunc (S.applyValues fRelated.generalValue)) ?_
      apply Reduce.step (S.applyFunc S.function)
      refine Reduce.step (S.applyValues listIsList.listLayout) ?_
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      refine Reduce.step (S.letBindingValue (.value (.nonNull .generalValueBlock))) ?_
      apply Reduce.step (S.letBinding (S.fieldValues rfl))
      refine Reduce.step (S.letBindingValue head₁IsGeneralValue) ?_
      apply Reduce.step (S.switchValue rfl)
      apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps applied₁) _)
      refine Reduce.step (S.letBindingValue result₁IsGeneralValue) ?_
      apply Reduce.step (S.letBinding (S.applyArg (S.fieldValues rfl)))
      apply Reduce.afterSteps (Steps.letBinding (Reduce.toSteps applied₂) _)
      refine Reduce.step (S.letBindingValue result₂IsGeneralValue) ?_
      apply Reduce.afterSteps
        (Steps.applyArg (Steps.applyArg (Steps.applyFunc (Steps.applyFunc map.steps))))
      apply Reduce.step (S.applyArg (S.applyArg (S.applyArg (S.fieldValues rfl))))
      apply Reduce.afterSteps (Steps.applyArg (Steps.applyArg (Reduce.toSteps recursive)))
      apply Reduce.step (S.applyArg (S.makeBlock rfl))
      apply Reduce.step (S.makeBlock rfl)
      exact .alreadyReduced

def equality : Expr :=
  .function nullableGeneralValueLayout
    (.function nullableGeneralValueLayout (.apply (.apply (.primitive (.cCall "caml_equal")) (.var 1)) (.var 0)))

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
    {domain codomain : PER Value}
    (domainIsGeneralValue : domain.RespectsLayout generalValueLayout)
    (codomainIsGeneralValue : codomain.RespectsLayout generalValueLayout)
    {f list}
    (fRelated : (@PER.closure Step S domain codomain).eq f f)
    (listRelated : (PER.list domain).eq list list)
    : Reduce Step (lengthMapWithFields f list) (.immediate ⟨1⟩) := by
  obtain ⟨length, isList⟩ :=
    PER.OxCamlList.isListOfGeneralValues domainIsGeneralValue.nullable listRelated
  obtain ⟨mapped, mappedIsList, mapReduces⟩ :=
    mapClosure.reduces codomainIsGeneralValue.nullable fRelated isList listRelated
  apply Reduce.afterSteps
    (Steps.applyFunc (Steps.applyArg (Steps.applyArg (Reduce.toSteps mapReduces))))
  apply Reduce.afterSteps
    (Steps.applyFunc (Steps.applyArg (Reduce.toSteps (lengthClosure.reduces mappedIsList))))
  apply Reduce.step (S.applyFunc (S.applyFunc S.function))
  refine Reduce.step (S.applyFunc (S.applyValues (.value (.nonNull .generalValueImmediate)))) ?_
  apply Reduce.step (S.applyFunc S.function)
  apply Reduce.afterSteps (Steps.applyArg (Reduce.toSteps (lengthClosure.reduces isList)))
  refine Reduce.step (S.applyValues (.value (.nonNull .generalValueImmediate))) ?_
  apply Reduce.step S.camlEqualImmediates
  simp
  exact .alreadyReduced

theorem _root_.Oxbow.Model.ModuleType.structuralRelationInScope!.fieldsRelated
    {Step : Expr → Expr → Prop} [S : StepRelation Step]
    {context : List (ModuleType SemanticTypeConstructor)}
    {dependencies : List (String × ModuleType SemanticTypeConstructor)}
    {absent : List (ModuleItemAbsentAtRuntime SemanticTypeConstructor)}
    {present : List (ModuleItemPresentAtRuntime SemanticTypeConstructor)}
    {v₁ v₂ : Value}
    (related :
      (@ModuleType.structuralRelationInScope! Step S context dependencies
        (.signature absent present)).eq v₁ v₂)
    : ∃ fields₁ fields₂,
        v₁ =
          .block (.noMutableFields { tag := 0, contents := .values fields₁ }) ∧
        v₂ =
          .block (.noMutableFields { tag := 0, contents := .values fields₂ }) ∧
        (present.foldr
          (fun item =>
            PER.cons
              (@item.structuralRelationInScope! Step S
                (ModuleType.signature absent present :: context)
                dependencies))
          PER.emptyList).eq fields₁ fields₂ := by
  rw [ModuleType.structuralRelationInScope!] at related
  generalize
    ModuleType.signature absent present :: context = innerContext at related ⊢
  induction absent with
  | nil =>
    cases related with
    | moduleRuntimeBlock fieldsRelated => exact ⟨_, _, rfl, rfl, fieldsRelated⟩
  | cons item absent stripped =>
    simp only [List.foldr] at related
    split at related
    · exact stripped related.1
    · exact stripped related

theorem _root_.Oxbow.SemanticTypes.PER.cons.field
    {α : Type} {items : List α} {relation : α → PER Value}
    {fields₁ fields₂ : List Value}
    (related :
      (items.foldr (fun item => PER.cons (relation item)) PER.emptyList).eq
        fields₁ fields₂)
    {index : Nat} {item : α} (lookup : items[index]? = .some item)
    : ∃ field₁ field₂,
        fields₁[index]? = .some field₁ ∧
        fields₂[index]? = .some field₂ ∧
        (relation item).eq field₁ field₂ := by
  induction items generalizing index fields₁ fields₂ with
  | nil => simp at lookup
  | cons head tail tailFields =>
    cases related with
    | cons headsRelated tailsRelated =>
      cases index with
      | zero =>
        cases lookup
        exact ⟨_, _, rfl, rfl, headsRelated⟩
      | succ index =>
        simp only [List.getElem?_cons_succ] at lookup ⊢
        exact tailFields tailsRelated lookup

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
  iterate 9
    obtain ⟨_, _, _, _, rfl, rfl, -, dependenciesInhabitTheirSignatures⟩ :=
      dependenciesInhabitTheirSignatures.cons
  obtain ⟨stdlib₁, _, stdlib₂, _, rfl, rfl, stdlibRelated, dependenciesInhabitTheirSignatures⟩ :=
    dependenciesInhabitTheirSignatures.cons
  obtain ⟨_, _, _, _, rfl, rfl, -, dependenciesInhabitTheirSignatures⟩ :=
    dependenciesInhabitTheirSignatures.cons
  obtain ⟨rfl, rfl⟩ := dependenciesInhabitTheirSignatures.nil
  cases stdlibSig with simp at stdlibValid | signature stdlibAbsent stdlibPresent =>
  obtain ⟨-, stdlibPresentValid⟩ := stdlibValid
  have stdlibLength := congrArg List.length stdlibPresentValid
  simp only [List.length_map, List.length_cons, List.length_nil, Nat.reduceAdd] at stdlibLength
  have appendValid := congrArg (·[36]?) stdlibPresentValid
  simp only [List.getElem?_map, List.getElem?_cons_succ, List.getElem?_cons_zero] at appendValid
  obtain ⟨appendItem, appendLookup, appendValid⟩ := Option.map_eq_some_iff.mp appendValid
  cases appendItem with simp at appendValid | val appendType =>
  cases appendType with (try simp at appendValid)
  | object _ _ rest => cases rest <;> simp at appendValid
  | poly appendLayout appendBody =>
  obtain ⟨rfl, appendValid⟩ := appendValid
  cases appendBody with (try simp at appendValid)
  | object _ _ rest => cases rest <;> simp at appendValid
  | arrow appendDomain appendCodomain =>
  obtain ⟨stdlibFields₁, stdlibFields₂, ⟨⟩, ⟨⟩, stdlibFieldsRelated⟩ :=
    ModuleType.structuralRelationInScope!.fieldsRelated stdlibRelated
  obtain ⟨stdlibLength₁, stdlibLength₂⟩ := PER.cons.lengths stdlibFieldsRelated
  obtain ⟨append₁, append₂, append₁Lookup, append₂Lookup, appendRelated⟩ :=
    PER.cons.field stdlibFieldsRelated appendLookup
  simp only
    [ ModuleItemPresentAtRuntime.structuralRelationInScope!
    , ValType.structuralRelationInScope! ] at appendRelated
  have appendIsAClosure := appendRelated .never
  cases appendIsAClosure
  rw [stdlibLength] at stdlibLength₁ stdlibLength₂
  clear stdlibRelated stdlibPresentValid stdlibLength stdlibFieldsRelated appendRelated appendLookup appendValid
  iterate 37
    cases stdlibFields₁ with
    | nil => simp at stdlibLength₁
    | cons _ stdlibFields₁ => ?_
  iterate 37
    cases stdlibFields₂ with
    | nil => simp at stdlibLength₂
    | cons _ stdlibFields₂ => ?_
  simp only [List.getElem?_cons_succ, List.getElem?_cons_zero, Option.some.injEq] at append₁Lookup append₂Lookup
  subst append₁Lookup append₂Lookup
  rw [ModuleType.structuralRelation!, refinedInterface, ModuleType.structuralRelationInScope!]
  simp only [List.foldr, ModuleItemAbsentAtRuntime.structuralRelationInScope!]
  refine ⟨sorry, ?_, ?_⟩
  · simp [-Value.valuesInBlock?]
    have computed :
        v₁.valuesInBlock?.map
            (fun fields f list =>
              (lengthMapWithIndices f list).substituteAll
                (fields.map fun value =>
                  { value, layout := .top, layoutCanRepresentValue := .top })) =
          some lengthMapWithFields := by
      apply Reduce.bindWithFuel reduction₁ (fuel := 1000)
      kernel_rfl
    split
    next fields computedFields =>
      intro typeVariables list listRelated _ _ f fRelated _ _ dependencyValues₁ _ _
      rw [computedFields] at computed
      have substituted := congrFun (congrFun (Option.some.inj computed) f) list
      simp only [Expr.substituteAll, Expr.substitute, lengthMapWithIndices, equality]
        at substituted
      have trueSubstituted (values : List ValueInLayout)
          : values.foldr (fun x (acc : Expr) => acc.substituteExpr (.val x.value))
              (.val (.immediate ⟨1#63⟩)) =
            .val (.immediate ⟨1#63⟩) := by
        induction values with
        | nil => rfl
        | cons _ _ tailSubstituted => simp only [List.foldr, tailSubstituted, Expr.substituteExpr]
      refine ⟨.immediate ⟨1⟩, .immediate ⟨1⟩, ?_, ?_, .true⟩
      · rw [substituted]
        exact
          lengthMap.holds
            (typeVariables 1).property
            (typeVariables 0).property
            fRelated
            listRelated
      · rw [trueSubstituted]
        exact .alreadyReduced
    next computedNothing =>
      rw [computedNothing] at computed
      cases computed
  · simp [-Value.valuesInBlock?]
    have computed :
        v₂.valuesInBlock?.map
            (fun fields f list =>
              (lengthMapWithIndices f list).substituteAll
                (fields.map fun value =>
                  { value, layout := .top, layoutCanRepresentValue := .top })) =
          some lengthMapWithFields := by
      apply Reduce.bindWithFuel reduction₂ (fuel := 1000)
      kernel_rfl
    split
    next fields computedFields =>
      intro typeVariables list listRelated _ _ f fRelated _ _ dependencyValues₁ _ _
      rw [computedFields] at computed
      have substituted := congrFun (congrFun (Option.some.inj computed) f) list
      simp only [Expr.substituteAll, Expr.substitute, lengthMapWithIndices, equality]
        at substituted
      have trueSubstituted (values : List ValueInLayout)
          : values.foldr (fun x (acc : Expr) => acc.substituteExpr (.val x.value))
              (.val (.immediate ⟨1#63⟩)) =
            .val (.immediate ⟨1#63⟩) := by
        induction values with
        | nil => rfl
        | cons _ _ tailSubstituted => simp only [List.foldr, tailSubstituted, Expr.substituteExpr]
      refine ⟨.immediate ⟨1⟩, .immediate ⟨1⟩, ?_, ?_, .true⟩
      · rw [substituted]
        exact
          lengthMap.holds
            (typeVariables 1).property
            (typeVariables 0).property
            fRelated
            listRelated
      · rw [trueSubstituted]
        exact .alreadyReduced
    next computedNothing =>
      rw [computedNothing] at computed
      cases computed
