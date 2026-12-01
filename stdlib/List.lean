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
  subst v₁ v₂
  refine ⟨sorry, ?_, ?_⟩
  · simp
    fail
  · simp
    sorry
