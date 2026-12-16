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
  | Obj_magic -> "obj_magic"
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

let shallow_name_of_immediate
    ({ bits_above_lsb } : Model.Value.immediate)
    : string =
  "imm_" ^ Int.to_string bits_above_lsb

let shallow_name_of_value : Model.Value.t -> string =
  let name_of_contents : Model.Value.contents -> string = function
    | Values _ -> "block"
    | Bytes _ -> "bytes"
    | Closure _ -> "closure"
    | Custom { payload; _ } -> Int64.to_string payload
  in
  function
  | Block (No_mutable_fields { block }) -> name_of_contents block.contents
  | Immediate imm -> shallow_name_of_immediate imm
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
  | In_context { ident } | Law { ident; _ } -> Ident.name ident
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

let shallow_name_of_pattern : Model.Expr.switch_pattern -> string = function
  | Immediate imm -> shallow_name_of_immediate imm
  | Block_tag tag -> "tag_" ^ Int.to_string tag

let shallow_name_of_precondition : Model.Focus.precondition -> string = function
  | Bind { ident; _ } -> Ident.name ident
  | Matched { pattern; scrutinee } ->
    shallow_name_of_expr scrutinee ^ "_matched_" ^ shallow_name_of_pattern pattern
  | Evaluated_to { expr; value } ->
    shallow_name_of_expr expr ^ "_eq_" ^ shallow_name_of_value value
  | Didn't_match { pattern; scrutinee } ->
    shallow_name_of_expr scrutinee ^ "_didn't_match_" ^ shallow_name_of_pattern pattern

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

type context =
  { parent : string Lazy.t option
  ; variables_in_scope : Ident.t list
  }

let name_free_variables
    ~(context : context)
    (expr : Model.Expr.t)
    : Model.Expr.t =
  let rec name_free_variables_at_depth
      (depth : int)
      (expr : Model.Expr.t)
      : Model.Expr.t =
    let under_binder = name_free_variables_at_depth (depth + 1) in
    let here = name_free_variables_at_depth depth in
    match expr with
    | Var { de_bruijn } when de_bruijn >= depth ->
      let ident = List.nth context.variables_in_scope (de_bruijn - depth) in
      In_context { ident }
    | Apply { func; arg } -> Apply { func = here func; arg = here arg }
    | Assign a -> Assign { a with value = here a.value }
    | Field f -> Field { f with within = here f.within }
    | For f ->
      For
        { f with
          start = here f.start
        ; stop = here f.stop
        ; body = under_binder f.body
        }
    | Function f -> Function { f with body = under_binder f.body }
    | Law { decl; ident } ->
      let inside =
        name_free_variables_at_depth (depth + List.length decl.parameters)
      in
      let clause (c : Model.Type.law_clause) =
        { c with lhs = inside c.lhs; rhs = inside c.rhs }
      in
      let decl =
        { decl with
          preconditions = List.map clause decl.preconditions
        ; conclusion = clause decl.conclusion
        }
      in
      Law { decl; ident }
    | Let_binding { bound; body } ->
      Let_binding
        { bound = { bound with value = here bound.value }
        ; body = under_binder body
        }
    | Let_rec { bindings; body } ->
      let inside =
        name_free_variables_at_depth (depth + List.length bindings)
      in
      let bindings =
        List.map
          (fun (bound : Model.Expr.bound) ->
             { bound with value = inside bound.value })
          bindings
      in
      Let_rec { bindings; body = inside body }
    | Mutable_let { bound; body } ->
      Mutable_let
        { bound = { bound with value = here bound.value }
        ; body = under_binder body
        }
    | Prove_me_safe p -> Prove_me_safe { p with expr = here p.expr }
    | Scalar_operation op ->
      let op : Model.Expr.Scalar_operation.t =
        match op with
        | Cast c -> Cast { c with arg = here c.arg }
        | Unary u -> Unary { u with arg = here u.arg }
        | Float_unary u -> Float_unary { u with arg = here u.arg }
        | Binary b -> Binary { b with lhs = here b.lhs; rhs = here b.rhs }
        | Float_binary b ->
          Float_binary { b with lhs = here b.lhs; rhs = here b.rhs }
      in
      Scalar_operation op
    | Send s ->
      Send
        { s with
          method_ = here s.method_
        ; obj = here s.obj
        ; args = List.map here s.args
        }
    | Static_catch { body; parameters; handler } ->
      Static_catch
        { body = here body
        ; parameters
        ; handler =
            name_free_variables_at_depth (depth + List.length parameters)
              handler
        }
    | Static_raise r -> Static_raise { r with args = List.map here r.args }
    | String_switch { scrutinee; cases; default } ->
      String_switch
        { scrutinee = here scrutinee
        ; cases =
            List.map
              (fun c ->
                 Model.Expr.{ c with
                   body_if_string_matched = here c.body_if_string_matched })
              cases
        ; default = Option.map here default
        }
    | Switch { scrutinee; cases; failaction } ->
      Switch
        { scrutinee = here scrutinee
        ; cases =
            List.map
              (fun c ->
                 Model.Expr.{ c with body_if_matched = here c.body_if_matched })
              cases
        ; failaction = Option.map here failaction
        }
    | Try_with t ->
      Try_with { t with body = here t.body; handler = under_binder t.handler }
    | While { condition; body } ->
      While { condition = here condition; body = here body }
    | Arbitrary
    | In_context _
    | Predef_exception _
    | Primitive _
    | Stuck
    | Value _
    | Var _
      -> expr
    | Mutable_var _ -> raise (Error.Message "focusing through a mutable variable")
  in
  match context.variables_in_scope with
  | [] -> expr
  | _ :: _ -> name_free_variables_at_depth 0 expr

let walk
    ({ expression; signature; dependencies } : To_model.implementation)
    : Model.Focus.collected =
  let all_live_preconditions_by_name = Misc.Stdlib.String.Tbl.create 0 in
  let all_obligations = Misc.Stdlib.String.Tbl.create 0 in
  let add_obligation
      ~(context : context)
      (name : string)
      (expr : Model.Expr.t)
      (semantic_type : Model.Type.t)
      : string =
    let parent = Option.map Lazy.force context.parent in
    let item = Model.Focus.Semantic_type_obligation { expr; semantic_type } in
    dedup_name_and_add name Model.Focus.{ parent; item } all_obligations
  in
  let extend_context
      ~(context : context)
      (precondition : unit -> Model.Focus.precondition)
      : context =
    let name = lazy (
      let parent = Option.map Lazy.force context.parent in
      let item = precondition () in
      dedup_name_and_add
        (shallow_name_of_precondition item)
        Model.Focus.{ parent; item }
        all_live_preconditions_by_name)
    in
    { context with parent = Some name }
  in
  let bind
      ~(context : context)
      ({ ident; type_or_unknown; _ } : Model.Expr.binder)
      definition
      : context =
    let extended =
      extend_context ~context (fun () ->
        match type_or_unknown with
        | Some semantic_type ->
          let definition = name_free_variables ~context definition in
          Bind { ident; semantic_type; definition }
        | None ->
          raise
            (Error.Message ("Missing type for binding " ^ Ident.name ident)))
    in
    { extended with variables_in_scope = ident :: context.variables_in_scope }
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
      { parent = None; variables_in_scope = [] }
  in
  let rec visit_expr
      ~(context : context)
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
      let expr = name_free_variables ~context expr in
      let name = shallow_name_of_expr expr in
      add_obligation ~context name expr semantic_type
      |> ignore
    | Switch
        { scrutinee
        ; cases
        ; failaction
        ; _
        } ->
      visit_expr ~context scrutinee;
      let context =
        visit_cases_and_accumulate_what_didn't_match
          ~scrutinee
          ~context
          cases
      in
      Option.iter (visit_expr ~context) failaction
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
  and visit_cases_and_accumulate_what_didn't_match
      ~(scrutinee : Model.Expr.t)
      ~(context : context)
      : Model.Expr.switch_case list -> context = begin function
    | [] -> context
    | { pattern; body_if_matched } :: subsequent_cases ->
      visit_expr
        ~context:(
          extend_context
            ~context
            (fun () -> Matched { scrutinee; pattern }))
        body_if_matched;
      visit_cases_and_accumulate_what_didn't_match
        ~scrutinee
        ~context:(
          extend_context
            ~context
            (fun () -> Didn't_match { scrutinee; pattern }))
        subsequent_cases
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
