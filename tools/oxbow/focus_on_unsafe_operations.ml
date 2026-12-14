let its_all_one_big_unsafe_operation = ref false

let walk_with_dependencies_already_in_context
    ~(signature : Model.Type.signature)
    (full_implementation : Model.Expr.t)
    : Model.Focus.t Misc.Stdlib.String.Map.t =
  if !its_all_one_big_unsafe_operation
  then
    Model.Focus.Semantic_type_obligation
      { expr = full_implementation
      ; semantic_type =
          Model.Type.First_class_module
            { signature = Model.Type.Signature signature }
      }
    |> Misc.Stdlib.String.Map.singleton "full"
  else
    failwith "TODO"

let walk
    ({ expression; signature; dependencies } : To_model.implementation)
    : Model.Focus.t Misc.Stdlib.String.Map.t =
  let with_dependencies_already_in_context =
    walk_with_dependencies_already_in_context ~signature expression
  in
  Misc.Stdlib.String.Map.map
    (fun focus ->
       List.fold_left
         (fun after (ident, signature) ->
            Model.Focus.Precondition
              { precondition =
                  Model.Focus.Bind
                    { ident
                    ; semantic_type =
                        Model.Type.First_class_module
                          { signature = Signature signature
                          }
                    ; definition = Model.Expr.Arbitrary
                    }
              ; after
              })
         focus
         dependencies)
    with_dependencies_already_in_context
