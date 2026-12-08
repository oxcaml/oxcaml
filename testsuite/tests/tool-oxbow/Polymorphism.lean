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
  have R {dependencies}
      : Reduce Step
          (Polymorphism.implementation.substituteCompilationUnits! dependencies)
          (.tagZeroImmutableBlock [.opaqueModule]) := by
    simp [Expr.substituteCompilationUnits!]
    apply Reduce.step; apply S.letBindingValue; constructor; constructor; constructor; simp
    apply Reduce.step; apply S.makeBlock; rfl
    apply Reduce.alreadyReduced
  have E₁ : v₁ = .tagZeroImmutableBlock [.opaqueModule] := S.deterministic reduction₁ R
  have E₂ : v₂ = .tagZeroImmutableBlock [.opaqueModule] := S.deterministic reduction₂ R
  subst E₁ E₂; simp
  constructor
  constructor
  case tailSatisfiesRelation => constructor
  intro functorParameter functorParameterInhabitsItsModuleType
  sorry
