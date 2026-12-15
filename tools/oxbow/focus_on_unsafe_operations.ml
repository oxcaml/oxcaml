let its_all_one_big_unsafe_operation = ref false

let shallow_name_of_primitive : Model.Expr.Primitive.t -> string = function
  | Array_get _ -> "array_get"
  | Array_length -> "array_length"
  | Array_set _ -> "array_set"
  | Atomic_add_field -> "atomic_add"
  | Atomic_compare_exchange_field -> "atomic_compare_and_exchange"
  | Atomic_compare_set_field -> "atomic_compare_and_set"
  | Atomic_exchange_field -> "atomic_exchange"
  | Atomic_fetch_add_field -> "atomic_fetch_and_add"
  | Atomic_land_field -> "atomic_and"
  | Atomic_load_field -> "atomic_get"
  | Atomic_lor_field -> "atomic_or"
  | Atomic_lxor_field -> "atomic_xor"
  | Atomic_set_field -> "atomic_set"
  | Atomic_sub_field -> "atomic_subtract"
  | Bigarray_dim _ -> "bigarray_dimension"
  | Bigarray_get _ -> "bigarray_get"
  | Bigarray_set _ -> "bigarray_set"
  | Bytes_get _ -> "bytes_get"
  | Bytes_length -> "bytes_length"
  | Bytes_set _ -> "bytes_set"
  | C_call _ -> "c_call"
  | Compile_time_constant _ -> "constant"
  | Continue -> "continue"
  | Cpu_relax -> "cpu_relax"
  | Discontinue | Discontinue_with_backtrace -> "discontinue"
  | Dls_get -> "domain_local_get"
  | Domain_index -> "domain_index"
  | Duplicate_array _ -> "copy_array"
  | Float_field _ | Mutable_field _ -> "get_field"
  | Get_idx -> "get_index"
  | Ignore -> "ignore"
  | Is_int -> "is_int"
  | Is_null -> "is_null"
  | Is_out -> "out_of_range"
  | Load _ -> "load"
  | Make_array _ -> "make_array"
  | Make_block _ | Make_float_block _ -> "make_block"
  | Make_lazy_block _ -> "make_lazy_block"
  | Not -> "not"
  | Obj_dup -> "copy_object"
  | Offset_ref _ -> "offset_ref"
  | Perform -> "perform"
  | Physical_equality -> "physically_equal"
  | Poll -> "poll"
  | Raise -> "raise"
  | Reperform -> "reperform"
  | Set_field _ | Set_field_computed | Set_float_field _ -> "set_field"
  | Set_idx -> "set_index"
  | Store _ -> "store"
  | String_get _ -> "string_get"
  | String_length -> "string_length"
  | Thread_self_id -> "thread_id"
  | Tls_get -> "thread_local_get"
  | Unbox_unit -> "unbox_unit"
  | With_stack | With_stack_preemptible -> "with_stack"

let shallow_name_of_scalar_operation : Model.Expr.Scalar_operation.t -> string =
  let open Model.Expr.Scalar_operation in
  let unary : Unary.t -> string = function
    | Bswap -> "byte_swap"
    | Neg -> "negate"
    | Not -> "bitwise_not"
    | Pred -> "predecessor"
    | Succ -> "successor"
  in
  let integral : Binary.Integral.t -> string = function
    | Add -> "add"
    | And -> "bitwise_and"
    | Div _ -> "divide"
    | Mod _ -> "remainder"
    | Mul -> "multiply"
    | Or -> "bitwise_or"
    | Sub -> "subtract"
    | Xor -> "bitwise_xor"
  in
  let integer_comparison : Binary.Integer_comparison.t -> string = function
    | Eq -> "equal"
    | Ne -> "not_equal"
    | Lt | Ult -> "less_than"
    | Gt | Ugt -> "greater_than"
    | Le | Ule -> "at_most"
    | Ge | Uge -> "at_least"
  in
  let binary : Binary.t -> string = function
    | Integral op -> integral op
    | Shift Lsl -> "shift_left"
    | Shift (Asr | Lsr) -> "shift_right"
    | Integer_comparison op -> integer_comparison op
    | Three_way_compare _ -> "compare"
  in
  let float_unary : Float_unary.t -> string = function
    | Abs -> "absolute_value"
    | Neg -> "negate"
  in
  let float_arithmetic : Float_binary.Arithmetic.t -> string = function
    | Add -> "add"
    | Div -> "divide"
    | Mul -> "multiply"
    | Sub -> "subtract"
  in
  let float_comparison : Float_binary.Comparison.t -> string = function
    | Eq -> "equal"
    | Ne -> "not_equal"
    | Lt -> "less_than"
    | Not_lt -> "not_less_than"
    | Gt -> "greater_than"
    | Not_gt -> "not_greater_than"
    | Le -> "at_most"
    | Not_le -> "not_at_most"
    | Ge -> "at_least"
    | Not_ge -> "not_at_least"
  in
  let float_binary : Float_binary.t -> string = function
    | Arithmetic op -> float_arithmetic op
    | Comparison op -> float_comparison op
    | Three_way_compare -> "compare"
  in
  function
  | Cast _ -> "cast"
  | Unary { operation; _ } -> unary operation
  | Binary { operation; _ } -> binary operation
  | Float_unary { operation; _ } -> float_unary operation
  | Float_binary { operation; _ } -> float_binary operation

let shallow_name_of_value : Model.Value.t -> string =
  let name_of_contents : Model.Value.contents -> string = function
    | Values _ -> "block"
    | Bytes _ -> "bytes"
    | Closure _ -> "closure"
    | Custom { payload; _ } -> Int64.to_string payload
  in
  function
  | Block (No_mutable_fields { block }) -> name_of_contents block.contents
  | Immediate { bits_above_lsb } -> Int.to_string bits_above_lsb
  | Null -> "null"

let rec shallow_name_of_expr : Model.Expr.t -> string = function
  | Apply { func; arg } ->
    shallow_name_of_expr func ^ "_of_" ^ shallow_name_of_expr arg
  | Arbitrary -> "arbitrary"
  | Assign { de_bruijn; value } ->
    "assigning_" ^
    shallow_name_of_expr value ^
    "_to_variable_" ^
    Int.to_string de_bruijn
  | Field { within; index } ->
    "field_" ^ Int.to_string index ^ "_of_" ^ shallow_name_of_expr within
  | For _ -> "for_loop"
  | Function _ -> "function"
  | In_context { ident } -> Ident.name ident
  | Let_binding { bound = { binder; value }; body }
  | Mutable_let { bound = { binder; value }; body } ->
    let value = shallow_name_of_expr value in
    let body = shallow_name_of_expr body in
    let before_body =
      if Ident.name binder.ident = "_"
      then ("seq_" ^ value ^ "_then_")
      else ("let_" ^ Ident.name binder.ident ^ "_eq_" ^ value ^ "_in_")
    in
    before_body ^ body
  | Let_rec _ -> "let_rec"
  | Mutable_var { de_bruijn }
  | Var { de_bruijn } ->
    "de_bruijn_" ^ Int.to_string de_bruijn
  | Predef_exception { name } -> name
  | Primitive p -> shallow_name_of_primitive p
  | Prove_me_safe { expr; _ } -> shallow_name_of_expr expr
  | Scalar_operation s -> shallow_name_of_scalar_operation s
  | Send _ -> "send"
  | Static_catch _ -> "static_catch"
  | Static_raise _ -> "static_raise"
  | String_switch { scrutinee; _ } | Switch { scrutinee; _ } ->
    "switch_" ^ shallow_name_of_expr scrutinee
  | Stuck -> "stuck"
  | Try_with { body; _ } -> "try_" ^ shallow_name_of_expr body
  | Value v -> shallow_name_of_value v
  | While _ -> "while_loop"

let shallow_name_of_precondition : Model.Focus.precondition -> string = function
  | Bind { ident; _ } -> Ident.name ident
  | Evaluated_to { expr; value } ->
    shallow_name_of_expr expr ^ "_eq_" ^ shallow_name_of_value value

let dedup_name_and_add
    (name : string)
    (value : 'v)
    (acc : 'v Misc.Stdlib.String.Tbl.t)
    : string =
  let rec try_add candidate suffix =
    if Misc.Stdlib.String.Tbl.mem acc candidate
    then try_add (name ^ "_" ^ Int.to_string suffix) (suffix + 1)
    else begin
      Misc.Stdlib.String.Tbl.add acc candidate value;
      candidate
    end
  in
  try_add name 2

let walk
    ({ expression; signature; dependencies } : To_model.implementation)
    : Model.Focus.collected =
  let all_live_preconditions_by_name = Misc.Stdlib.String.Tbl.create 0 in
  let all_obligations = Misc.Stdlib.String.Tbl.create 0 in
  let add_obligation
      ~(context : string Lazy.t option)
      (name : string)
      (expr : Model.Expr.t)
      (semantic_type : Model.Type.t)
      : string =
    let parent = Option.map Lazy.force context in
    let item = Model.Focus.Semantic_type_obligation { expr; semantic_type } in
    dedup_name_and_add name Model.Focus.{ parent; item } all_obligations
  in
  let extend_context
      ~(context : string Lazy.t option)
      (precondition : unit -> Model.Focus.precondition)
      : string Lazy.t option =
    Some
      (lazy
         (let parent = Option.map Lazy.force context in
          let item = precondition () in
          dedup_name_and_add
            (shallow_name_of_precondition item)
            Model.Focus.{ parent; item }
            all_live_preconditions_by_name))
  in
  let bind
      ~(context : string Lazy.t option)
      ({ ident; type_or_unknown; _ } : Model.Expr.binder)
      definition
      : string Lazy.t option =
    extend_context ~context (fun () ->
      match type_or_unknown with
      | Some semantic_type -> Bind { ident; semantic_type; definition }
      | None ->
        raise (Error.Message ("Missing type for binding " ^ Ident.name ident)))
  in
  let context =
    List.fold_right
      (fun (ident, signature) context ->
         extend_context ~context (fun () ->
           Bind
             { ident
             ; semantic_type = First_class_module { signature = Signature signature }
             ; definition = Arbitrary
             }))
      dependencies
      None
  in
  let rec visit_expr
      ~(context : string Lazy.t option)
      : Model.Expr.t -> unit = begin function
    | Apply { func; arg } ->
      visit_expr ~context func;
      visit_expr ~context arg
    | Assign { value; _ } -> visit_expr ~context value
    | Field { within; _ } -> visit_expr ~context within
    | Function { parameter; body } ->
      visit_expr ~context:(bind ~context parameter Arbitrary) body
    | Let_binding { bound = { binder; value }; body } ->
      visit_expr ~context value;
      visit_expr ~context:(bind ~context binder value) body
    | Prove_me_safe { expr; semantic_type } ->
      let name = shallow_name_of_expr expr in
      add_obligation ~context name expr semantic_type
      |> ignore
    (* Then, a bunch of expressions that do nothing: *)
    | Arbitrary
    | In_context _
    | Mutable_var _
    | Predef_exception _
    | Primitive _
    | Stuck
    | Value _
    | Var _
      -> ()
    (* Then, future work to do: *)
    | other ->
      let serialized = Serialize.expr other |> Json.to_string_pretty in
      raise (Error.Message ("Cannot yet focus within " ^ serialized))
    end
  in
  if !its_all_one_big_unsafe_operation
  then
    First_class_module { signature = Signature signature }
    |> add_obligation ~context "full" expression
    |> ignore
  else visit_expr ~context expression;
  { preconditions = all_live_preconditions_by_name
  ; obligations = all_obligations
  }
