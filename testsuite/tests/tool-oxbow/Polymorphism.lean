import extracted_oxcaml_polymorphism
import Oxbow.SemanticTypes
open Oxbow.Extracted
open Oxbow.Model
open Oxbow.Reduction
open Oxbow.SemanticTypes

abbrev refinedInterface : ModuleType SemanticTypeConstructor :=
  let either : ModulePath := .compilationUnit "Stdlib__Either"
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

@[simp]
abbrev expectedRelation : PER Value :=
  Polymorphism.dependencies.enforceModularityAndPartialEquivalence
    fun refinedSignatures =>
      PER.moduleRuntimeBlock
        (PER.cons
          sorry
          PER.emptyList)

abbrev actualRelation {Step} [S : StepRelation Step] : PER Value :=
  Polymorphism.dependencies.enforceModularityAndPartialEquivalence
    (fun refinedSignatures =>
      @refinedInterface.structuralRelation! Step S refinedSignatures.reverse)

example {Step} [S : StepRelation Step]
    : @actualRelation Step S = @expectedRelation := by
  unfold actualRelation expectedRelation
  congr
  funext refinedSignatures
  simp
  congr
  sorry

example
    : Polymorphism.implementation.wellTyped
        refinedInterface
        Polymorphism.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  sorry
