open Fexpr_to_flambda_commons

(* CR mshinwell: This should not be hardcoded - machine_width should flow
   through properly *)
let machine_width = Target_system.Machine_width.Sixty_four

let targetint (i : Fexpr.targetint) : Targetint_32_64.t =
  Targetint_32_64.of_int64 machine_width i

let targetint_31_63 (i : Fexpr.targetint) : Target_ocaml_int.t =
  (* CR mshinwell: machine_width should be passed through properly here *)
  Target_ocaml_int.of_int64 machine_width i

let vec128 bits : Vector_types.Vec128.Bit_pattern.t =
  Vector_types.Vec128.Bit_pattern.of_bits bits

let vec256 bits : Vector_types.Vec256.Bit_pattern.t =
  Vector_types.Vec256.Bit_pattern.of_bits bits

let vec512 bits : Vector_types.Vec512.Bit_pattern.t =
  Vector_types.Vec512.Bit_pattern.of_bits bits

let mask bits : Vector_types.Mask.Bit_pattern.t =
  Vector_types.Mask.Bit_pattern.of_bits bits

let tag_scannable (tag : Fexpr.tag_scannable) : Tag.Scannable.t =
  Tag.Scannable.create_exn tag

let immediate i =
  (* CR mshinwell: This should not be hardcoded - machine_width should flow
     through properly *)
  i
  |> Targetint_32_64.of_string machine_width
  |> Target_ocaml_int.of_targetint machine_width

let float32 f = f |> Numeric_types.Float32_by_bit_pattern.create

let float f = f |> Numeric_types.Float_by_bit_pattern.create

let value_class ~may_be_ooh_block ~may_be_heap_block =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:false
    ~may_be_ooh_block ~may_be_heap_block

let rec subkind (sk : Fexpr.subkind) : Flambda_kind.With_subkind.t =
  let shaped subkind = Flambda_kind.With_subkind.create subkind Non_nullable in
  match sk with
  | Anything -> Flambda_kind.With_subkind.any_non_null_value
  | Boxed_float32 -> shaped Boxed_float32
  | Boxed_float -> shaped Boxed_float
  | Boxed_int32 -> shaped Boxed_int32
  | Boxed_int64 -> shaped Boxed_int64
  | Boxed_nativeint -> shaped Boxed_nativeint
  | Boxed_vec128 -> shaped Boxed_vec128
  | Boxed_vec256 -> shaped Boxed_vec256
  | Boxed_vec512 -> shaped Boxed_vec512
  | Boxed_mask -> shaped Boxed_mask
  | Tagged_immediate -> Flambda_kind.With_subkind.tagged_immediate
  | Gc_ignorable ->
    Flambda_kind.With_subkind.of_scannable_class
      (value_class ~may_be_ooh_block:true ~may_be_heap_block:false)
  | Variant { consts; non_consts } ->
    let consts =
      consts |> List.map targetint_31_63 |> Target_ocaml_int.Set.of_list
    in
    let non_consts =
      non_consts
      |> List.map (fun (tag, sk) ->
          ( tag_scannable tag,
            match sk with
            | None ->
              Flambda_kind.With_subkind.Non_null_value_subkind.Undetermined
            | Some sk ->
              Flambda_kind.With_subkind.Non_null_value_subkind.Determined
                ( Flambda_kind.Block_shape.Scannable Value_only,
                  List.map value_kind_with_subkind sk ) ))
      |> Tag.Scannable.Map.of_list
    in
    Flambda_kind.With_subkind.variant ~consts ~non_consts Non_nullable
  | Float_block { num_fields } -> shaped (Float_block { num_fields })
  | Float_array -> shaped Float_array
  | Immediate_array -> shaped Immediate_array
  | Value_array -> shaped Value_array
  | Generic_array -> shaped Generic_array
  | Unboxed_float32_array -> shaped Unboxed_float32_array
  | Untagged_int_array -> shaped Untagged_int_array
  | Untagged_int8_array -> shaped Untagged_int8_array
  | Untagged_int16_array -> shaped Untagged_int16_array
  | Unboxed_int32_array -> shaped Unboxed_int32_array
  | Unboxed_int64_array -> shaped Unboxed_int64_array
  | Unboxed_nativeint_array -> shaped Unboxed_nativeint_array
  | Unboxed_vec128_array -> shaped Unboxed_vec128_array
  | Unboxed_vec256_array -> shaped Unboxed_vec256_array
  | Unboxed_vec512_array -> shaped Unboxed_vec512_array
  | Unboxed_mask_array -> shaped Unboxed_mask_array
  | Unboxed_product_array -> shaped Unboxed_product_array

and value_kind_with_subkind :
    Fexpr.kind_with_subkind -> Flambda_kind.With_subkind.t = function
  | Value (sk, nullable) -> (
    let kind = subkind sk in
    match nullable with
    | Non_nullable -> kind
    | Nullable ->
      Flambda_kind.With_subkind.of_value_subkind
        { (Flambda_kind.With_subkind.value_subkind kind) with null = true })
  | Naked_number nnk -> Flambda_kind.With_subkind.of_naked_number_kind nnk
  | Region -> Flambda_kind.With_subkind.region
  | Rec_info -> Flambda_kind.With_subkind.rec_info

let value_kind_with_subkind_opt :
    Fexpr.kind_with_subkind option -> Flambda_kind.With_subkind.t = function
  | Some kind -> value_kind_with_subkind kind
  | None -> Flambda_kind.With_subkind.any_value

let arity a =
  Flambda_arity.create_singletons (List.map value_kind_with_subkind a)

let const (c : Fexpr.const) : Reg_width_const.t =
  match c with
  | Tagged_immediate i -> Reg_width_const.tagged_immediate (i |> immediate)
  | Naked_immediate i -> Reg_width_const.naked_immediate (i |> immediate)
  | Naked_float f -> Reg_width_const.naked_float (f |> float)
  | Naked_float32 f -> Reg_width_const.naked_float32 (f |> float32)
  | Naked_int8 i -> Reg_width_const.naked_int8 i
  | Naked_int16 i -> Reg_width_const.naked_int16 i
  | Naked_int32 i -> Reg_width_const.naked_int32 i
  | Naked_int64 i -> Reg_width_const.naked_int64 i
  | Naked_nativeint i -> Reg_width_const.naked_nativeint (i |> targetint)
  | Naked_vec128 bits -> Reg_width_const.naked_vec128 (bits |> vec128)
  | Naked_vec256 bits -> Reg_width_const.naked_vec256 (bits |> vec256)
  | Naked_vec512 bits -> Reg_width_const.naked_vec512 (bits |> vec512)
  | Naked_mask bits -> Reg_width_const.naked_mask (bits |> mask)
  | Null -> Reg_width_const.const_null
  | Poison (kind, name) ->
    let kind = Flambda_kind.With_subkind.kind (value_kind_with_subkind kind) in
    Reg_width_const.const_poison kind name

let rec rec_info env (ri : Fexpr.rec_info) : Rec_info_expr.t =
  let module US = Rec_info_expr.Unrolling_state in
  match ri with
  | Depth d -> Rec_info_expr.const ~depth:(Finite d) ~unrolling:US.not_unrolling
  | Infinity -> Rec_info_expr.const ~depth:Infinity ~unrolling:US.not_unrolling
  | Do_not_inline -> Rec_info_expr.do_not_inline
  | Var dv -> Rec_info_expr.var (find_var env dv)
  | Succ ri -> Rec_info_expr.succ (rec_info env ri)
  | Unroll (u, Depth d) ->
    Rec_info_expr.const ~depth:(Finite d)
      ~unrolling:(US.unrolling ~remaining_depth:u)
  | Unroll (u, Infinity) ->
    Rec_info_expr.const ~depth:Infinity
      ~unrolling:(US.unrolling ~remaining_depth:u)
  | Unroll (d, ri) -> Rec_info_expr.unroll_to d (rec_info env ri)

let coercion env (co : Fexpr.coercion) : Coercion.t =
  match co with
  | Id -> Coercion.id
  | Change_depth { from; to_ } ->
    Coercion.change_depth_never_id ~from:(rec_info env from)
      ~to_:(rec_info env to_)

let rec simple env (s : Fexpr.simple) : Simple.t =
  match s with
  | Var { txt = v; loc } -> (
    match VM.find_opt v env.variables with
    | None ->
      Misc.fatal_errorf "Unbound variable %s : %a" v print_scoped_location loc
    | Some var -> Simple.var var)
  | Const c -> Simple.const (const c)
  | Symbol sym -> Simple.symbol (get_symbol env sym)
  | Coerce (s, co) -> Simple.apply_coercion (simple env s) (coercion env co)

let field_of_block env (v : Fexpr.field_of_block) =
  let simple =
    match v with
    | Symbol s -> Simple.symbol (get_symbol env s)
    | Const cst -> Simple.const (const cst)
    | Dynamically_computed var ->
      let var = find_var env var in
      Simple.var var
  in
  Simple.With_debuginfo.create simple Debuginfo.none

let or_variable f env (ov : _ Fexpr.or_variable) : _ Or_variable.t =
  match ov with
  | Const c -> Const (f c)
  | Var v -> Var (find_var env v, Debuginfo.none)

let alloc_mode_for_allocations env (alloc : Fexpr.alloc_mode_for_allocations) =
  match alloc with
  | Heap { alloc_region } ->
    let alloc_region = find_region env alloc_region in
    Alloc_mode.For_allocations.heap ~alloc_region
  | Local { alloc_region; region } ->
    let alloc_region = find_region env alloc_region in
    let region = find_region env region in
    Alloc_mode.For_allocations.local ~alloc_region ~region

let alloc_mode_for_applications env
    (alloc : Fexpr.region Fexpr.alloc_mode_for_applications) =
  match alloc with
  | Not_alloc_stack { alloc_region } ->
    let alloc_region = find_region env alloc_region in
    Alloc_mode.For_applications.not_alloc_stack ~alloc_region
  | Maybe_alloc_stack { alloc_region; region; ghost_region } ->
    let alloc_region = find_region env alloc_region in
    let region = find_region env region in
    let ghost_region = find_region env ghost_region in
    Alloc_mode.For_applications.maybe_alloc_stack ~alloc_region ~region
      ~ghost_region

let prim env ((p, args) : Fexpr.prim) : Flambda_primitive.t =
  let args = List.map (simple env) args in
  Fexpr_prim.ToFlambda.prim env p args

let convert_recursive_flag (flag : Fexpr.is_recursive) : Recursive.t =
  match flag with Recursive -> Recursive | Nonrecursive -> Non_recursive

let defining_expr env (named : Fexpr.named) : Flambda.Named.t =
  match named with
  | Simple s -> Flambda.Named.create_simple (simple env s)
  | Prim p ->
    let p = prim env p in
    Flambda.Named.create_prim p Debuginfo.none
  | Rec_info ri ->
    let ri = rec_info env ri in
    Flambda.Named.create_rec_info ri
  | Closure _ -> assert false

module Acc = struct
  type closure_info =
    { code_id : Code_id.t;
      slot_offsets_at_definition : Slot_offsets.t
          (* note: this last field is not a property of the current closure, but
             rather a property of its point of definition (i.e. the state of the
             slot_offsets right before we entered the current closure). It's
             mainly stored here for efficiency reasons. *)
    }

  type t =
    { slot_offsets : Slot_offsets.t;
      code_slot_offsets : Slot_offsets.t Code_id.Map.t;
      closure_infos : closure_info list
    }

  let empty =
    { slot_offsets = Slot_offsets.empty;
      code_slot_offsets = Code_id.Map.empty;
      closure_infos = []
    }

  let add_set_of_closures_offsets ~is_phantom t set_of_closures =
    let slot_offsets =
      Slot_offsets.add_set_of_closures t.slot_offsets ~is_phantom
        set_of_closures
    in
    { t with slot_offsets }

  let push_closure_info ~code_id t =
    { t with
      slot_offsets = Slot_offsets.empty;
      closure_infos =
        { code_id; slot_offsets_at_definition = t.slot_offsets }
        :: t.closure_infos
    }

  let pop_closure_info t =
    let closure_info, closure_infos =
      match t.closure_infos with
      | [] -> Misc.fatal_error "pop_closure_info called on empty stack"
      | closure_info :: closure_infos -> closure_info, closure_infos
    in
    let code_slot_offsets =
      Code_id.Map.add closure_info.code_id t.slot_offsets t.code_slot_offsets
    in
    ( closure_info,
      { closure_infos;
        code_slot_offsets;
        slot_offsets = closure_info.slot_offsets_at_definition
      } )
end

module RE = Flambda2_simplify.Rebuilt_expr

let are_rebuilding = Are_rebuilding_terms.are_rebuilding

let cost_metrics_of_set_of_closures set =
  let slot_size_of_code_ids =
    Function_slot.Map.fold
      (fun function_slot
           (code_id : Function_declarations.code_id_in_function_declaration)
           sizes ->
        match code_id with
        | Code_id { code_id; only_full_applications = _ } ->
          Code_id.Map.add code_id (Function_slot.size function_slot) sizes
        | Deleted _ -> sizes)
      (Function_declarations.funs (Set_of_closures.function_decls set))
      Code_id.Map.empty
  in
  Cost_metrics.set_of_closures set ~find_code_characteristics:(fun code_id ->
      (* Strictly speaking wrong, but good enough for now (if we care about the
         code size for fexpr input, we can always write it explicitly) *)
      { cost_metrics = Cost_metrics.zero;
        function_slot_size = Code_id.Map.find code_id slot_size_of_code_ids
      })

let cost_metrics_of_named (named : Flambda.Named.t) =
  match named with
  | Simple simple -> Cost_metrics.from_size (Code_size.simple simple)
  | Prim (prim, _) ->
    Cost_metrics.from_size (Code_size.prim ~machine_width prim)
  | Set_of_closures (set, _) -> cost_metrics_of_set_of_closures set
  | Static_consts _ ->
    (* We only care about the code size within closures, and those can't contain
       static consts. *)
    Cost_metrics.zero
  | Rec_info _ -> Cost_metrics.zero

let create_let bound named ~body =
  RE.create_let are_rebuilding bound (Or_null.this named) ~body
    ~free_names_of_defining_expr:(Flambda.Named.free_names named)
    ~cost_metrics_of_defining_expr:(cost_metrics_of_named named)

let set_of_closures env fun_decls value_slots =
  let fun_decls : Function_declarations.t =
    let translate_fun_decl (fun_decl : Fexpr.fun_decl) :
        Function_slot.t * Code_id.t =
      let code_id = find_code_id env fun_decl.code_id in
      let function_slot =
        (* By default, pun the code id as the function slot *)
        fun_decl.function_slot |> Option.value ~default:fun_decl.code_id
      in
      let function_slot = find_function_slot env function_slot in
      function_slot, code_id
    in
    List.map translate_fun_decl fun_decls
    |> Function_slot.Lmap.of_list
    |> Function_slot.Lmap.map
         (fun code_id : Function_declarations.code_id_in_function_declaration ->
           Code_id { code_id; only_full_applications = false })
    |> Function_declarations.create
  in
  let value_slots = Option.value value_slots ~default:[] in
  let value_slots : Simple.t Value_slot.Map.t =
    let convert ({ var; value; kind } : Fexpr.one_value_slot) =
      let kind =
        match kind with
        | None -> Flambda_kind.value
        | Some naked_number_kind -> Flambda_kind.naked_number naked_number_kind
      in
      let value_slot = fresh_or_existing_value_slot env var kind in
      if not (Flambda_kind.equal (Value_slot.kind value_slot) kind)
      then
        (* This can happen if an occurrence of the value slot, such as a
           projection (which assumes kind [Value], see [Fexpr_prim]), was
           encountered before this definition. *)
        Misc.fatal_errorf
          "Value slot %s: kind %a does not match kind %a of a previous \
           occurrence of this slot"
          var.txt Flambda_kind.print kind Flambda_kind.print
          (Value_slot.kind value_slot);
      value_slot, simple env value
    in
    List.map convert value_slots |> Value_slot.Map.of_list
  in
  Set_of_closures.create ~value_slots ~dbg:Debuginfo.none fun_decls

let apply_cont env acc ({ cont; args; trap_action } : Fexpr.apply_cont) =
  let trap_action : Trap_action.t option =
    trap_action
    |> Option.map (fun (ta : Fexpr.trap_action) : Trap_action.t ->
        match ta with
        | Push { exn_handler } ->
          let exn_handler, _ = find_cont env exn_handler in
          Push { exn_handler }
        | Pop { exn_handler; raise_kind } ->
          let exn_handler, _ = find_cont env exn_handler in
          Pop { exn_handler; raise_kind })
  in
  let c, arity = find_cont env cont in
  (if List.length args <> arity
   then
     let cont_str =
       match cont with
       | Special Done -> "ret"
       | Special Error -> "exn"
       | Named { txt = cont_id; _ } -> cont_id
     in
     Misc.fatal_errorf "wrong continuation arity %s" cont_str);
  let args = List.map (simple env) args in
  acc, Flambda.Apply_cont.create c ~args ~dbg:Debuginfo.none ?trap_action

let continuation_sort (sort : Fexpr.continuation_sort) : Continuation.Sort.t =
  match sort with
  | Normal -> Normal_or_exn
  | Exn -> Normal_or_exn
  | Define_root_symbol -> Define_root_symbol

let rec expr env acc (e : Fexpr.expr) : _ * RE.t =
  match e with
  | Let { bindings = []; _ } -> assert false (* should not be possible *)
  | Let
      { bindings = { defining_expr = Closure { alloc; _ }; _ } :: _ as bindings;
        value_slots;
        body;
        is_phantom
      } ->
    let name_mode =
      if is_phantom then Name_mode.phantom else Name_mode.normal
    in
    let binding_to_var_and_closure_binding : Fexpr.let_binding -> _ = function
      | { var; defining_expr = Closure binding; needed_by_phantom_let = _ } ->
        var, binding
      | { var = { txt = _; loc };
          defining_expr = Simple _ | Prim _ | Rec_info _;
          _
        } ->
        Misc.fatal_errorf "Cannot use 'and' with non-closure: %a"
          print_scoped_location loc
    in
    let vars_and_closure_bindings =
      List.map binding_to_var_and_closure_binding bindings
    in
    let bound_vars, env =
      let convert_binding env (var, _) : Bound_var.t * env =
        let var, var_duid, env = fresh_var env var Flambda_kind.value in
        let var = Bound_var.create var var_duid name_mode in
        var, env
      in
      map_accum_left convert_binding env vars_and_closure_bindings
    in
    let bound = Bound_pattern.set_of_closures bound_vars in
    let closure_bindings = List.map snd vars_and_closure_bindings in
    let soc = set_of_closures env closure_bindings value_slots in
    let name_mode = Bound_pattern.name_mode bound in
    let is_phantom = Name_mode.is_phantom name_mode in
    let acc = Acc.add_set_of_closures_offsets ~is_phantom acc soc in
    let alloc_mode = alloc_mode_for_allocations env alloc in
    let named = Flambda.Named.create_set_of_closures ~alloc_mode soc in
    let acc, body = expr env acc body in
    acc, create_let bound named ~body
  | Let
      { bindings =
          { defining_expr = Simple _ | Prim _ | Rec_info _; _ } :: _ :: _;
        _
      } ->
    Misc.fatal_errorf
      "Multiple let bindings only allowed when defining closures"
  | Let { value_slots = Some _; _ } ->
    Misc.fatal_errorf "'with' clause only allowed when defining closures"
  | Let
      { bindings = [{ var; defining_expr = d; needed_by_phantom_let = _ }];
        body;
        value_slots = None;
        is_phantom
      } ->
    let named = defining_expr env d in
    let id, id_duid, env = fresh_var env var (Flambda.Named.kind named) in
    let acc, body = expr env acc body in
    let name_mode =
      if is_phantom then Name_mode.phantom else Name_mode.normal
    in
    let var = Bound_var.create id id_duid name_mode in
    let bound = Bound_pattern.singleton var in
    acc, create_let bound named ~body
  | Let_cont { recursive; body; bindings = [{ name; params; sort; handler }] }
    ->
    let sort =
      sort |> Option.value ~default:(Normal : Fexpr.continuation_sort)
    in
    let is_exn_handler =
      match sort with Exn -> true | Normal | Define_root_symbol -> false
    in
    let sort = continuation_sort sort in
    let arity =
      match recursive with
      | Nonrecursive -> List.length params
      | Recursive invariant_params ->
        List.length invariant_params + List.length params
    in
    let name, body_env =
      if is_exn_handler
      then fresh_exn_cont env name ~arity
      else fresh_cont env name ~sort ~arity
    in
    let acc, body = expr body_env acc body in
    let create_params env params =
      let env, parameters =
        List.fold_right
          (fun ({ param; kind; needed_by_phantom_let = _ } :
                 Fexpr.kinded_parameter) (env, args) ->
            let kind = value_kind_with_subkind_opt kind in
            let var, var_duid, env =
              fresh_var env param (Flambda_kind.With_subkind.kind kind)
            in
            let param = Bound_parameter.create var kind var_duid in
            env, param :: args)
          params (env, [])
      in
      env, Bound_parameters.create parameters
    in
    let env, invariant_params =
      match recursive with
      | Nonrecursive -> env, Bound_parameters.empty
      | Recursive invariant_params -> create_params body_env invariant_params
    in
    let handler_env, params = create_params env params in
    let acc, handler = expr handler_env acc handler in
    let handler =
      RE.Continuation_handler.create params ~handler ~is_exn_handler
    in
    let let_cont =
      match recursive with
      | Nonrecursive ->
        RE.create_non_recursive_let_cont are_rebuilding name handler ~body
      | Recursive _ ->
        let handlers = Continuation.Lmap.singleton name handler in
        RE.create_recursive_let_cont are_rebuilding ~invariant_params handlers
          ~body
    in
    acc, let_cont
  | Let_cont _ -> failwith "TODO andwhere"
  | Apply_cont ac ->
    let acc, ac = apply_cont env acc ac in
    acc, RE.create_apply_cont ~is_cold:false ac
  | Switch { scrutinee; cases } ->
    let (acc, build_let_ks), arms =
      List.fold_left_map
        (fun (acc, build_let_ks)
             ({ tag; action; annotations } : Fexpr.switch_case) ->
          let arm apply = Switch_arm.create ~annotations apply in
          match action with
          | Named_cont apply ->
            (* CR mshinwell: Should get machine_width from fexpr context when
               available *)
            let acc, apply = apply_cont env acc apply in
            ( (acc, build_let_ks),
              (Target_ocaml_int.of_int machine_width tag, arm apply) )
          | Inlined_goto body ->
            let (acc : Acc.t), build_let, (apply : Apply_cont_expr.t) =
              inlined_goto env acc body
            in
            let build_let_ks (acc : Acc.t) body =
              let acc, let_k = build_let acc body in
              build_let_ks acc let_k
            in
            ( (acc, build_let_ks),
              (Target_ocaml_int.of_int machine_width tag, arm apply) ))
        (acc, fun acc e -> acc, e)
        cases
    in
    let arms = Target_ocaml_int.Map.of_list arms in
    build_let_ks acc
    @@ RE.create_switch are_rebuilding ~is_cold:false
         (Flambda.Switch.create ~condition_dbg:Debuginfo.none
            ~scrutinee:(simple env scrutinee) ~arms)
  | Let_symbol { bindings; value_slots; body } ->
    (* Desugar the abbreviated form for a single set of closures *)
    let found_explicit_set = ref false in
    let closures_in_implicit_set =
      List.filter_map
        (fun (binding : Fexpr.symbol_binding) ->
          match binding with
          | Closure clo -> Some clo
          | Set_of_closures _ ->
            found_explicit_set := true;
            None
          | Data _ | Code _ | Deleted_code _ -> None)
        bindings
    in
    let bindings =
      match closures_in_implicit_set, value_slots with
      | _ :: _, _ when !found_explicit_set ->
        Misc.fatal_error "Cannot mix implicit and explicit sets of closures"
      | [], Some _ -> Misc.fatal_error "Found closure elements but no closures"
      | [], None -> bindings
      | _, _ ->
        let implicit_set : Fexpr.static_set_of_closures =
          { bindings = closures_in_implicit_set; elements = value_slots }
        in
        (* Will replace the first closure found with the set and the rest with
         * nothing *)
        let found_the_first_closure = ref false in
        List.filter_map
          (fun (binding : Fexpr.symbol_binding) ->
            match binding with
            | Closure _ ->
              if !found_the_first_closure
              then None
              else (
                found_the_first_closure := true;
                Some (Set_of_closures implicit_set : Fexpr.symbol_binding))
            | Data _ | Code _ | Deleted_code _ | Set_of_closures _ ->
              Some binding)
          bindings
    in
    let bound_static, env =
      let process_binding env (b : Fexpr.symbol_binding) :
          Bound_static.Pattern.t * env =
        match b with
        | Code { id; _ } ->
          (* All code ids were bound at the beginning; see
             [bind_all_code_ids_and_function_slots] *)
          let code_id = find_code_id env id in
          Bound_static.Pattern.code code_id, env
        | Deleted_code id ->
          let code_id = find_code_id env id in
          Bound_static.Pattern.code code_id, env
        | Data { symbol; _ } ->
          let symbol = declare_symbol env symbol in
          Bound_static.Pattern.block_like symbol, env
        | Set_of_closures soc ->
          let closure_binding env
              ({ symbol; fun_decl = { function_slot; code_id; _ } } :
                Fexpr.static_closure_binding) =
            let symbol = declare_symbol env symbol in
            let function_slot =
              function_slot |> Option.value ~default:code_id
            in
            let function_slot = find_function_slot env function_slot in
            (function_slot, symbol), env
          in
          let closure_symbols, env =
            map_accum_left closure_binding env soc.bindings
          in
          ( Bound_static.Pattern.set_of_closures
              (closure_symbols |> Function_slot.Lmap.of_list),
            env )
        | Closure _ -> assert false
        (* should have been filtered out above *)
      in
      map_accum_left process_binding env bindings
    in
    let bound_static = bound_static |> Bound_static.create in
    let static_const env acc (b : Fexpr.symbol_binding) :
        _ * Flambda.Static_const_or_code.t =
      let static_const const =
        acc, Flambda.Static_const_or_code.create_static_const const
      in
      let module SC = Static_const in
      match b with
      | Data { symbol = _; defining_expr = def } -> (
        match def with
        | Block { tag; mutability; elements = args } ->
          let tag = tag_scannable tag in
          static_const
            (SC.block tag mutability Value_only
               (List.map (field_of_block env) args))
        | Boxed_float32 f ->
          static_const (SC.boxed_float32 (or_variable float32 env f))
        | Boxed_float f ->
          static_const (SC.boxed_float (or_variable float env f))
        | Boxed_int32 i ->
          static_const (SC.boxed_int32 (or_variable Fun.id env i))
        | Boxed_int64 i ->
          static_const (SC.boxed_int64 (or_variable Fun.id env i))
        | Boxed_nativeint i ->
          static_const (SC.boxed_nativeint (or_variable targetint env i))
        | Boxed_vec128 i ->
          static_const (SC.boxed_vec128 (or_variable vec128 env i))
        | Boxed_vec256 i ->
          static_const (SC.boxed_vec256 (or_variable vec256 env i))
        | Boxed_vec512 i ->
          static_const (SC.boxed_vec512 (or_variable vec512 env i))
        | Boxed_mask i -> static_const (SC.boxed_mask (or_variable mask env i))
        | Immutable_float_block elements ->
          static_const
            (SC.immutable_float_block
               (List.map (or_variable float env) elements))
        | Immutable_float_array elements ->
          static_const
            (SC.immutable_float_array
               (List.map (or_variable float env) elements))
        | Immutable_float32_array elements ->
          static_const
            (SC.immutable_float32_array
               (List.map (or_variable float32 env) elements))
        | Immutable_value_array elements ->
          static_const
            (SC.immutable_value_array (List.map (field_of_block env) elements))
        | Immutable_int_array elements ->
          static_const
            (SC.immutable_int_array
               (List.map (or_variable targetint_31_63 env) elements))
        | Immutable_int8_array elements ->
          static_const
            (SC.immutable_int8_array
               (List.map (or_variable Fun.id env) elements))
        | Immutable_int16_array elements ->
          static_const
            (SC.immutable_int16_array
               (List.map (or_variable Fun.id env) elements))
        | Immutable_int32_array elements ->
          static_const
            (SC.immutable_int32_array
               (List.map (or_variable Fun.id env) elements))
        | Immutable_int64_array elements ->
          static_const
            (SC.immutable_int64_array
               (List.map (or_variable Fun.id env) elements))
        | Immutable_nativeint_array elements ->
          static_const
            (SC.immutable_nativeint_array
               (List.map (or_variable targetint env) elements))
        | Immutable_vec128_array elements ->
          static_const
            (SC.immutable_vec128_array
               (List.map (or_variable vec128 env) elements))
        | Immutable_vec256_array elements ->
          static_const
            (SC.immutable_vec256_array
               (List.map (or_variable vec256 env) elements))
        | Immutable_vec512_array elements ->
          static_const
            (SC.immutable_vec512_array
               (List.map (or_variable vec512 env) elements))
        | Immutable_mask_array elements ->
          static_const
            (SC.immutable_mask_array (List.map (or_variable mask env) elements))
        | Empty_array array_kind -> static_const (SC.empty_array array_kind)
        | Immutable_string s -> static_const (SC.immutable_string s))
      | Set_of_closures { bindings; elements } ->
        let fun_decls =
          List.map
            (fun (b : Fexpr.static_closure_binding) -> b.fun_decl)
            bindings
        in
        let set = set_of_closures env fun_decls elements in
        static_const (SC.set_of_closures set)
      | Closure _ -> assert false (* should have been filtered out above *)
      | Deleted_code _ -> acc, Flambda.Static_const_or_code.deleted_code
      | Code
          { id;
            newer_version_of;
            param_arity;
            ret_arity;
            recursive;
            inline;
            params_and_body;
            code_size;
            is_tupled;
            stub;
            loopify;
            result_mode;
            fdo_entry_annotation
          } ->
        let code_id = find_code_id env id in
        let newer_version_of = Option.map (find_code_id env) newer_version_of in
        let env = enter_code env in
        let params_arity =
          match param_arity with
          | Some ar -> arity ar
          | None ->
            List.map
              (fun ({ kind; _ } : Fexpr.kinded_parameter) ->
                value_kind_with_subkind_opt kind)
              params_and_body.params
            |> Flambda_arity.create_singletons
        in
        let result_arity =
          match ret_arity with
          | None ->
            Flambda_arity.create_singletons [Flambda_kind.With_subkind.any_value]
          | Some ar -> arity ar
        in
        let params_and_body, acc =
          let { Fexpr.params; closure_var; region_vars; depth_var; body } =
            params_and_body
          in
          let params, env =
            map_accum_left
              (fun env
                   ({ param; kind; needed_by_phantom_let = _ } :
                     Fexpr.kinded_parameter) ->
                let kind = value_kind_with_subkind_opt kind in
                let var, var_duid, env =
                  fresh_var env param (Flambda_kind.With_subkind.kind kind)
                in
                let param = Bound_parameter.create var kind var_duid in
                param, env)
              env params
          in
          let my_closure, _my_closure_duid, env =
            fresh_var env closure_var Flambda_kind.value
          in
          let my_alloc_mode, env =
            match region_vars with
            | Not_alloc_stack { alloc_region } ->
              let alloc_region, _duid, env =
                fresh_var env alloc_region Flambda_kind.region
              in
              Alloc_mode.For_applications.not_alloc_stack ~alloc_region, env
            | Maybe_alloc_stack { alloc_region; region; ghost_region } ->
              let alloc_region, _duid, env =
                fresh_var env alloc_region Flambda_kind.region
              in
              let region, _duid, env =
                fresh_var env region Flambda_kind.region
              in
              let ghost_region, _duid, env =
                fresh_var env ghost_region Flambda_kind.region
              in
              ( Alloc_mode.For_applications.maybe_alloc_stack ~alloc_region
                  ~region ~ghost_region,
                env )
          in
          let my_depth, _my_depth, env =
            fresh_var env depth_var Flambda_kind.rec_info
          in
          (* CR sspies: In the future, consider propagating these debug UIDs. *)
          let return_arity = Flambda_arity.cardinal_unarized result_arity in
          (* The continuations of the code are only referred to as [ret] and
             [exn] *)
          let return_continuation = Continuation.create ~sort:Return () in
          let exn_continuation = Continuation.create () in
          let env =
            { env with
              done_continuation = return_continuation, return_arity;
              error_continuation =
                Exn_continuation.create ~exn_handler:exn_continuation
                  ~extra_args:[]
            }
          in
          let acc = Acc.push_closure_info acc ~code_id in
          let acc, body = expr env acc body in
          let _closure_info, acc = Acc.pop_closure_info acc in
          let params_and_body =
            RE.Function_params_and_body.create ~return_continuation
              ~exn_continuation
              (Bound_parameters.create params)
              ~body ~my_closure ~my_alloc_mode ~my_depth
          in
          params_and_body, acc
        in
        let free_names_of_params_and_body =
          RE.Function_params_and_body.free_names params_and_body
        in
        let is_my_closure_used =
          RE.Function_params_and_body.is_my_closure_used params_and_body
        in
        let recursive = convert_recursive_flag recursive in
        let cost_metrics =
          match code_size with
          | Some code_size ->
            Cost_metrics.from_size (Code_size.of_int code_size)
          | None -> RE.Function_params_and_body.cost_metrics params_and_body
        in
        let params_and_body =
          RE.Function_params_and_body.to_function_params_and_body
            params_and_body are_rebuilding
        in
        let result_mode =
          match result_mode with
          | Not_alloc_stack -> Lambda.not_alloc_stack
          | Maybe_alloc_stack -> Lambda.maybe_alloc_stack
        in
        let inline =
          inline |> Option.value ~default:Inline_attribute.Default_inline
        in
        let loopify =
          loopify
          |> Option.value
               ~default:Loopify_attribute.Default_loopify_and_not_tailrec
        in
        (* CR ncourant: allow fexpr to specify modes? *)
        let param_modes =
          List.map
            (fun _ -> Alloc_mode.For_types.heap)
            (Flambda_arity.unarize params_arity)
        in
        let code =
          (* CR mshinwell: [inlining_decision] should maybe be set properly *)
          Code.create code_id ~params_and_body ~free_names_of_params_and_body
            ~newer_version_of ~params_arity ~param_modes
            ~first_complex_local_param:
              (First_complex_local_param.Index
                 (Flambda_arity.num_params params_arity))
            ~result_arity ~result_types:Unknown ~result_mode ~stub ~inline
            ~zero_alloc_attribute:Default_zero_alloc
              (* CR gyorsh: should [check] be set properly? *)
            ~is_a_functor:false ~is_opaque:false ~recursive
            ~cost_metrics (* CR poechsel: grab inlining arguments from fexpr. *)
            ~inlining_arguments:(Inlining_arguments.create ~round:0)
            ~poll_attribute:Default ~regalloc_attribute:Default_regalloc
            ~regalloc_param_attribute:Default_regalloc_params ~cold:false
            ~dbg:Debuginfo.none
            ~fdo_entry_annotation:
              (Option.value fdo_entry_annotation
                 ~default:Fdo_annotation.With_body_hash.empty)
            ~is_tupled ~is_my_closure_used
            ~inlining_decision:Never_inline_attribute
            ~absolute_history:
              (Inlining_history.Absolute.empty (Current_unit.get_cu_exn ()))
            ~relative_history:Inlining_history.Relative.empty ~loopify
        in
        acc, Flambda.Static_const_or_code.create_code code
    in
    let acc, static_const_group =
      List.fold_left_map
        (fun acc binding -> static_const env acc binding)
        acc bindings
    in
    let static_consts = Flambda.Static_const_group.create static_const_group in
    let acc, body = expr env acc body in
    ( acc,
      create_let
        (Bound_pattern.static bound_static)
        (Flambda.Named.create_static_consts static_consts)
        ~body )
  | Apply
      { func;
        call_kind;
        alloc_mode;
        inlined;
        inlining_state;
        continuation;
        exn_continuation;
        args;
        arities;
        callsite_counter
      } ->
    let continuation = find_result_cont env continuation in
    let return_mode = alloc_mode_for_applications env alloc_mode in
    let call_kind, args_arity, return_arity =
      match call_kind with
      | Function (Direct { code_id; function_slot = _ }) ->
        let code_id = find_code_id env code_id in
        let params_arity =
          (* CR mshinwell: This needs fixing to cope with the fact that the
             arities have moved onto [Apply_expr] *)
          Flambda_arity.create_singletons
            (List.map (fun _ -> Flambda_kind.With_subkind.any_value) args)
        in
        let return_arity =
          match arities with
          | None ->
            Flambda_arity.create_singletons [Flambda_kind.With_subkind.any_value]
          | Some { ret_arity; _ } -> arity ret_arity
        in
        Call_kind.direct_function_call code_id, params_arity, return_arity
      | Function Indirect -> (
        match arities with
        | Some { params_arity = Some params_arity; ret_arity } ->
          let params_arity = arity params_arity in
          let return_arity = arity ret_arity in
          ( Call_kind.indirect_function_call_known_arity ~code_ids:Unknown,
            params_arity,
            return_arity )
        | None | Some { params_arity = None; ret_arity = _ } ->
          let params_arity =
            (* CR mshinwell: This needs fixing to cope with the fact that the
               arities have moved onto [Apply_expr] *)
            Flambda_arity.create_singletons
              (List.map (fun _ -> Flambda_kind.With_subkind.any_value) args)
          in
          let return_arity =
            (* CR mshinwell: This needs fixing to cope with the fact that the
               arities have moved onto [Apply_expr] *)
            Flambda_arity.create_singletons [Flambda_kind.With_subkind.any_value]
          in
          ( Call_kind.indirect_function_call_unknown_arity,
            params_arity,
            return_arity ))
      | C_call { alloc = needs_caml_c_call; fat_ptr_arg_starts } -> (
        match arities with
        | Some { params_arity = Some params_arity; ret_arity } ->
          let params_arity = arity params_arity in
          let return_arity = arity ret_arity in
          ( Call_kind.c_call ~needs_caml_c_call ~is_c_builtin:false
              ~fat_ptr_arg_starts ~effects:Arbitrary_effects
              ~coeffects:Has_coeffects,
            params_arity,
            return_arity )
        | None | Some { params_arity = None; ret_arity = _ } ->
          Misc.fatal_errorf "Must specify arities for C call")
      | Method { kind; obj } ->
        let params_arity =
          (* CR mshinwell: This needs fixing to cope with the fact that the
             arities have moved onto [Apply_expr] *)
          Flambda_arity.create_singletons
            (List.map (fun _ -> Flambda_kind.With_subkind.any_value) args)
        in
        let return_arity =
          (* CR mshinwell: This needs fixing to cope with the fact that the
             arities have moved onto [Apply_expr] *)
          Flambda_arity.create_singletons [Flambda_kind.With_subkind.any_value]
        in
        ( Call_kind.method_call kind ~obj:(simple env obj),
          params_arity,
          return_arity )
    in
    let inlined : Inlined_attribute.t =
      match inlined with
      | None | Some Default_inlined -> Default_inlined
      | Some Hint_inlined -> Hint_inlined
      | Some Forward_inlined -> Forward_inlined
      | Some Always_inlined -> Always_inlined Expected_to_be_used
      | Some (Unroll n) -> Unroll (n, Expected_to_be_used)
      | Some Never_inlined -> Never_inlined
    in
    let inlining_state =
      match inlining_state with
      | Some { depth } ->
        (* TODO inlining arguments *)
        Inlining_state.create
          ~arguments:(Inlining_arguments.create ~round:0)
          ~depth ~stub_depth:0
      | None -> Inlining_state.default ~round:0
    in
    let exn_continuation =
      let c, ea = exn_continuation in
      let ea =
        List.map (fun (s, k) -> simple env s, value_kind_with_subkind k) ea
      in
      find_exn_cont env c ea
    in
    let apply =
      Flambda.Apply.create
        ~callee:(Option.map (simple env) func)
        ~continuation exn_continuation
        ~args:((List.map (simple env)) args)
        ~args_arity ~return_arity ~call_kind ~return_mode Debuginfo.none
        ~callsite_counter ~inlined ~inlining_state ~probe:None ~position:Normal
        ~yielding:May_yield ~relative_history:Inlining_history.Relative.empty
    in
    acc, RE.create_apply are_rebuilding ~is_cold:false apply
  | Invalid -> acc, RE.create_invalid (Message "Invalid from fexpr")

and inlined_goto env acc (handler_body : Fexpr.expr) =
  let acc, handler = expr env acc handler_body in
  let handler =
    RE.Continuation_handler.create Bound_parameters.empty ~handler
      ~is_exn_handler:false
  in
  (* no need to propagate env, nothing here can nor should be used elsewhere *)
  let cont = Continuation.create ~name:"branch_k" ~sort:Normal_or_exn () in
  let apply = Flambda.Apply_cont.create cont ~args:[] ~dbg:Debuginfo.none in
  let build_let acc body =
    acc, RE.create_non_recursive_let_cont are_rebuilding cont handler ~body
  in
  acc, build_let, apply

let bind_all_code_ids_and_function_slots env (unit : Fexpr.flambda_unit) =
  let add_code_id_of_slot code_ids_of_slots (fun_decl : Fexpr.fun_decl) =
    ( fun_decl.code_id,
      Option.value fun_decl.function_slot ~default:fun_decl.code_id )
    :: code_ids_of_slots
  in
  let rec go env fs_size_of_code_ids code_ids_of_slots (e : Fexpr.expr) =
    match e with
    | Let_symbol { bindings; body; _ } ->
      let env, fs_size_of_code_ids, code_ids_of_slots =
        List.fold_left
          (fun (env, fs_size_of_code_ids, code_ids_of_slots)
               (binding : Fexpr.symbol_binding) ->
            match binding with
            | Deleted_code id ->
              let _ = fresh_or_existing_code_id env id in
              env, fs_size_of_code_ids, code_ids_of_slots
            | Code { id; params_and_body; is_tupled; _ } ->
              let code_id = fresh_or_existing_code_id env id in
              let function_slot_size =
                (* CR ncourant: this is only correct as long as fexpr does not
                   support unboxed products *)
                Function_slot.size_from_arity
                  ~num_complex_params:(List.length params_and_body.params)
                  ~is_tupled
              in
              let fs_size_of_code_ids =
                Code_id.Map.add code_id function_slot_size fs_size_of_code_ids
              in
              go env fs_size_of_code_ids code_ids_of_slots params_and_body.body
            | Closure { fun_decl; _ } ->
              let code_ids_of_slots =
                add_code_id_of_slot code_ids_of_slots fun_decl
              in
              env, fs_size_of_code_ids, code_ids_of_slots
            | Set_of_closures { bindings; _ } ->
              let code_ids_of_slots =
                List.fold_left
                  (fun code_ids_of_slots
                       (binding : Fexpr.static_closure_binding) ->
                    add_code_id_of_slot code_ids_of_slots binding.fun_decl)
                  code_ids_of_slots bindings
              in
              env, fs_size_of_code_ids, code_ids_of_slots
            | Data _ -> env, fs_size_of_code_ids, code_ids_of_slots)
          (env, fs_size_of_code_ids, code_ids_of_slots)
          bindings
      in
      go env fs_size_of_code_ids code_ids_of_slots body
    | Let { bindings; body; value_slots; _ } ->
      let code_ids_of_slots =
        List.fold_left
          (fun code_ids_of_slots (binding : Fexpr.let_binding) ->
            match binding.defining_expr with
            | Closure fun_decl -> add_code_id_of_slot code_ids_of_slots fun_decl
            | Simple _ | Prim _ | Rec_info _ -> code_ids_of_slots)
          code_ids_of_slots bindings
      in
      Option.iter
        (List.iter (fun { Fexpr.var; kind; value = _ } ->
             let kind =
               match kind with
               | None -> Flambda_kind.value
               | Some naked_number_kind ->
                 Flambda_kind.naked_number naked_number_kind
             in
             fresh_or_existing_value_slot env var kind |> ignore))
        value_slots;
      go env fs_size_of_code_ids code_ids_of_slots body
    | Let_cont { body; bindings; _ } ->
      let env, fs_size_of_code_ids, code_ids_of_slots =
        List.fold_left
          (fun (env, fs_size_of_code_ids, code_ids_of_slots)
               (binding : Fexpr.continuation_binding) ->
            go env fs_size_of_code_ids code_ids_of_slots binding.handler)
          (env, fs_size_of_code_ids, code_ids_of_slots)
          bindings
      in
      go env fs_size_of_code_ids code_ids_of_slots body
    | Apply _ | Apply_cont _ | Switch _ | Invalid ->
      env, fs_size_of_code_ids, code_ids_of_slots
  in
  let env, fs_size_of_code_ids, code_ids_of_slots =
    go env Code_id.Map.empty [] unit.body
  in
  List.fold_left
    (fun env (code_id, function_slot) ->
      let code_id = find_code_id env code_id in
      let size = Code_id.Map.find code_id fs_size_of_code_ids in
      let _ = fresh_or_existing_function_slot env function_slot ~size in
      env)
    env code_ids_of_slots

type conv_result =
  { unit : Flambda_unit.t;
    code_slot_offsets : Slot_offsets.t Code_id.Map.t
  }

let conv comp_unit (fexpr : Fexpr.flambda_unit) : conv_result =
  let module_symbol =
    Flambda2_import.Symbol.for_compilation_unit comp_unit
    |> Symbol.create_wrapped
  in
  let env = init_env () in
  let { done_continuation = return_continuation, _;
        error_continuation;
        toplevel_alloc_region;
        _
      } =
    env
  in
  let exn_continuation = Exn_continuation.exn_handler error_continuation in
  let env = bind_all_code_ids_and_function_slots env fexpr in
  let acc, body = expr env Acc.empty fexpr.body in
  let body = RE.to_expr body are_rebuilding in
  let code_slot_offsets = acc.Acc.code_slot_offsets in
  let unit =
    Flambda_unit.create ~return_continuation ~exn_continuation
      ~toplevel_my_alloc_region:toplevel_alloc_region ~body ~module_symbol
  in
  { unit; code_slot_offsets }
