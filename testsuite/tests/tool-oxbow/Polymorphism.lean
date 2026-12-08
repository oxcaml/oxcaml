import extracted_oxcaml_polymorphism
import Oxbow.SemanticTypes
open Oxbow.SemanticTypes
open Oxbow.Model
open Oxbow.Reduction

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
        Oxbow.Extracted.Polymorphism.interface := by simp

example
    : Oxbow.Extracted.Polymorphism.implementation.wellTyped
        refinedInterface
        Oxbow.Extracted.Polymorphism.dependencies := by
  intro
    Step S refinedSignatures signaturesRefineDependencies context dependencies₁
    dependencies₂ dependenciesInhabitTheirSignatures implementation₁
    implementation₂ v₁ reduction₁ v₂ reduction₂
  subst context implementation₁ implementation₂
  sorry
