import extracted_oxcaml_polymorphism
import Oxbow.SemanticTypes
open Oxbow.Extracted
open Oxbow.Model
open Oxbow.Reduction
open Oxbow.SemanticTypes

@[simp]
def either : ModulePath := .compilationUnit "Stdlib__Either"

abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  let t : ModuleItemAbsentAtRuntime _ :=
    .typeDecl (.mk [.genVal] (.abstract .genVal .parametric))
  let x : ModuleItemPresentAtRuntime _ :=
    .val
      (.poly .genVal
        (.constr (.inModule either 0)
          [ .constr (.inModule (.inContext 0) 0) [.var 0]
          , .constr (.inModule (.inContext 0) 0) [.var 0]
          ]))
  let functorArgumentX : ModuleType Parametric :=
    .signature (absent := [t]) (present := [x])
  let y : ModuleItemPresentAtRuntime _ :=
    .val
      (.poly .genVal
        (.poly .genVal
          (.constr (.inModule either 0)
            [ .constr
                (.inModule (.submodule (.inContext 1) 0) 0)
                [.var 0]
            , .constr
                (.inModule (.submodule (.inContext 1) 0) 0)
                [.var 1]
            ])))
  let m : ModuleItemPresentAtRuntime _ :=
    .mod
      (.functor
        (.applicative functorArgumentX)
        (.signature (absent := []) (present := [y])))
  .signature
    (absent := [])
    (present := [m])

example
    : refinedInterface.validWrtExtraction
        Polymorphism.interface := by simp

example
    : Polymorphism.implementation.wellTyped
        refinedInterface
        Polymorphism.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  have reduction : Reduce Step Polymorphism.implementation _ :=
    Expr.reduceToValueWithFuel?.refinesReduction (fuel := 3) rfl
  cases S.deterministic reduction₁ reduction
  cases S.deterministic reduction₂ reduction
  clear reduction₁ reduction₂
  simp
  constructor
  constructor
  case tailSatisfiesRelation => constructor
  intro functorParameter functorParameterInhabitsItsModuleType; simp
  cases functorParameter with simp at functorParameterInhabitsItsModuleType | @signature absents presents =>
  obtain ⟨⟨absent, ⟨absentEq, absentParameterizeEq⟩⟩, ⟨present, ⟨presentEq, presentParameterizeEq⟩⟩⟩ := functorParameterInhabitsItsModuleType
  subst absentEq presentEq
  cases absent with simp at absentParameterizeEq | @typeDecl absent =>
  cases absent with simp at absentParameterizeEq | @mk parameterLayouts absent =>
  obtain ⟨rfl, absentParameterizeEq⟩ := absentParameterizeEq
  cases absent with simp at absentParameterizeEq | @abstract layout _ t =>
  obtain ⟨rfl, absentParameterizeEq⟩ := absentParameterizeEq; clear absentParameterizeEq
  cases present with simp at presentParameterizeEq | @val present =>
  cases present with try simp at presentParameterizeEq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at presentParameterizeEq
  | @poly layout present =>
  obtain ⟨rfl, presentParameterizeEq⟩ := presentParameterizeEq
  cases present with simp at presentParameterizeEq | @constr typeConstr types =>
  cases typeConstr with simp at presentParameterizeEq | @inModule within index =>
  obtain ⟨⟨rfl, rfl⟩, presentParameterizeEq⟩ := presentParameterizeEq
  cases types with simp at presentParameterizeEq | @cons type₁ types =>
  cases types with simp at presentParameterizeEq | @cons type₂ types =>
  cases types with simp at presentParameterizeEq | @nil =>
  obtain ⟨type₁Eq, type₂Eq⟩ := presentParameterizeEq
  cases type₁ with try simp at type₁Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₁Eq
  | @constr typeConstr types =>
  cases typeConstr with simp at type₁Eq | @inModule within index =>
  obtain ⟨⟨rfl, rfl⟩, ⟨type₁, ⟨rfl, type₁Eq⟩⟩⟩ := type₁Eq
  cases type₁ with try simp at type₁Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₁Eq
  | @var deBruijn =>
  subst type₁Eq
  cases type₂ with try simp at type₂Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₂Eq
  | @constr typeConstr types =>
  cases typeConstr with simp at type₂Eq | @inModule within index =>
  obtain ⟨⟨rfl, rfl⟩, ⟨type₂, ⟨rfl, type₂Eq⟩⟩⟩ := type₂Eq
  cases type₂ with try simp at type₂Eq
  | @object methodNames methodTypes rest =>
    cases rest <;> simp at type₂Eq
  | @var deBruijn =>
  subst type₂Eq
  /- phew -/
  constructor
  constructor
  sorry
