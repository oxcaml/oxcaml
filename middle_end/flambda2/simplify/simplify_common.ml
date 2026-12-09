(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2019 OCamlPro SAS                                    *)
(*   Copyright 2014--2019 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Simplify_import

type after_rebuild =
  Rebuilt_expr.t -> Upwards_acc.t -> Rebuilt_expr.t * Upwards_acc.t

type 'a rebuild =
  'a ->
  Upwards_acc.t ->
  after_rebuild:after_rebuild ->
  Rebuilt_expr.t * Upwards_acc.t

type 'a down_to_up =
  Downwards_acc.t -> 'a -> Simplified_expr.t * Downwards_acc.t

type 'a expr_simplifier =
  Downwards_acc.t ->
  'a ->
  down_to_up:Simplified_expr.t down_to_up ->
  Simplified_expr.t * Downwards_acc.t

type simplify_toplevel =
  Downwards_acc.t ->
  Expr.t ->
  return_continuation:Continuation.t ->
  return_arity:[`Complex] Flambda_arity.t ->
  exn_continuation:Continuation.t ->
  Rebuilt_expr.t * Upwards_acc.t

type simplify_function_body =
  Downwards_acc.t ->
  Expr.t ->
  return_continuation:Continuation.t ->
  return_arity:[`Complex] Flambda_arity.t ->
  exn_continuation:Continuation.t ->
  loopify_state:Loopify_state.t ->
  params:Bound_parameters.t ->
  implicit_params:Bound_parameters.t ->
  Rebuilt_expr.t * Upwards_acc.t

let simplify_projection dacc ~original_term ~deconstructing ~shape ~result_var
    ~result_kind =
  let denv = DA.denv dacc in
  let denv = DE.define_variable denv result_var result_kind in
  let env = DE.typing_env denv in
  match T.meet_shape env deconstructing ~shape with
  | Bottom ->
    let denv =
      DE.add_equation_on_variable denv (Bound_var.var result_var)
        (T.bottom result_kind)
    in
    let dacc = DA.with_denv dacc denv in
    Simplify_primitive_result.create_invalid dacc
  | Ok env ->
    let denv = DE.with_typing_env denv env in
    let dacc = DA.with_denv dacc denv in
    Simplify_primitive_result.create original_term ~try_reify:true dacc

let update_exn_continuation_extra_args uacc ~exn_cont_use_id apply =
  let exn_cont_rewrite =
    UE.find_apply_cont_rewrite (UA.uenv uacc)
      (Exn_continuation.exn_handler (Apply.exn_continuation apply))
  in
  match exn_cont_rewrite with
  | None -> apply
  | Some rewrite ->
    Apply.with_exn_continuation apply
      (Expr_builder.rewrite_exn_continuation rewrite exn_cont_use_id
         (Apply.exn_continuation apply))

(* generate the projection of the i-th field of a n-tuple *)
let project_tuple ~machine_width ~dbg ~size ~field tuple =
  let module BAK = P.Block_access_kind in
  let bak : BAK.t =
    Values
      { field_kind = Any_value;
        tag = Known Tag.Scannable.zero;
        size = Known (Target_ocaml_int.of_int machine_width size)
      }
  in
  let mutability : Mutability.t = Immutable in
  let field = Target_ocaml_int.of_int machine_width field in
  let prim =
    P.Unary (Block_load { kind = bak; mut = mutability; field }, tuple)
  in
  Named.create_prim prim dbg

let split_direct_over_application apply ~callee's_code_id
    ~callee's_code_metadata =
  let apply_alloc_mode = Apply.return_mode apply in
  let callee's_params_arity =
    Code_metadata.params_arity callee's_code_metadata
  in
  let num_non_unarized_params =
    Flambda_arity.num_params callee's_params_arity
  in
  let args_arity = Apply.args_arity apply in
  let num_non_unarized_args = Flambda_arity.num_params args_arity in
  assert (num_non_unarized_params < num_non_unarized_args);
  let args = Apply.args apply in
  let first_args, remaining_args =
    Misc.Stdlib.List.split_at
      (Flambda_arity.cardinal_unarized callee's_params_arity)
      args
  in
  let remaining_arity =
    Flambda_arity.partially_apply args_arity
      ~num_non_unarized_params_provided:num_non_unarized_params
  in
  assert (
    List.compare_length_with remaining_args
      (Flambda_arity.cardinal_unarized remaining_arity)
    = 0);
  let func_var = Variable.create "full_apply" K.value in
  let func_var_duid = Flambda_debug_uid.none in
  let result_mode = Code_metadata.result_mode callee's_code_metadata in
  let outer_apply_alloc_mode = apply_alloc_mode in
  let needs_region, inner_apply_alloc_mode =
    (* If the function being called might do a local allocation that escapes,
       then we need a region for such function's return value, unless the
       allocation mode of the [Apply] is already [Local]. Note that we must not
       add an extra region if the allocation mode of the [Apply] is [Local],
       otherwise the allocation stack pointer might be reset (by the
       [End_region] primitive corresponding to such region) whilst the return
       value is still live (and with the caller expecting such value to have
       been allocated in their region). *)
    match result_mode with
    | Not_alloc_stack ->
      ( None,
        Alloc_mode.For_applications.not_alloc_stack
          ~alloc_region:
            (match apply_alloc_mode with
            | Not_alloc_stack { alloc_region }
            | Maybe_alloc_stack { alloc_region; _ } ->
              alloc_region) )
    | Maybe_alloc_stack -> (
      match apply_alloc_mode with
      | Not_alloc_stack { alloc_region } ->
        let region = Variable.create "over_app_region" K.region in
        let ghost_region = Variable.create "over_app_ghost_region" K.region in
        ( Some (region, ghost_region, Continuation.create ()),
          Alloc_mode.For_applications.maybe_alloc_stack ~alloc_region ~region
            ~ghost_region )
      | Maybe_alloc_stack _ -> None, apply_alloc_mode)
  in
  let perform_over_application =
    let continuation =
      (* If there is no need for a new region, then the second (over)
         application jumps directly to the return continuation of the original
         [Apply]. Otherwise it will need to go through [cont], which we define
         below, so that the [End_region] marker for the new region can be
         inserted. *)
      match needs_region with
      | None -> Apply.continuation apply
      | Some (_, _, cont) -> Apply.Result_continuation.Return cont
    in
    Apply.create
      ~callee:(Some (Simple.var func_var))
      ~continuation
      (Apply.exn_continuation apply)
      ~args:remaining_args ~args_arity:remaining_arity
      ~return_arity:(Apply.return_arity apply)
      ~call_kind:Call_kind.indirect_function_call_unknown_arity
      ~return_mode:outer_apply_alloc_mode
      (Apply.dbg apply)
      (* The source call has a single counter, on the full application of the
         callee below. This application of its result has none. *)
      ~callsite_counter:None ~inlined:(Apply.inlined apply)
      ~inlining_state:(Apply.inlining_state apply)
      ~probe:(Apply.probe apply) ~position:(Apply.position apply)
      ~yielding:(Apply.yielding apply)
      ~relative_history:(Apply.relative_history apply)
  in
  let perform_over_application_free_names =
    Apply.free_names perform_over_application
  in
  let perform_over_application =
    match needs_region with
    | None -> Expr.create_apply perform_over_application
    | Some (region, ghost_region, after_over_application) ->
      (* This wraps both applications (the full application and the second
         application) with [Begin_region] ... [End_region] for both the normal
         and ghost regions. The applications might raise an exception, but that
         doesn't need any special handling, since we're not actually introducing
         any more local allocations here. (Missing the [End_region]s on the
         exceptional return path is fine, c.f. the usual compilation of [try ...
         with] -- see [Closure_conversion].) *)
      let over_application_results =
        List.mapi
          (fun i kind ->
            let result_var =
              Variable.create ("result" ^ string_of_int i) (KS.kind kind)
            in
            let result_var_duid = Flambda_debug_uid.none in
            BP.create result_var kind result_var_duid)
          (Flambda_arity.unarize (Apply.return_arity apply))
      in
      let call_return_continuation, call_return_continuation_free_names =
        match Apply.continuation apply with
        | Return return_cont ->
          let apply_cont =
            Apply_cont.create return_cont
              ~args:(List.map BP.simple over_application_results)
              ~dbg:(Apply.dbg apply)
          in
          Expr.create_apply_cont apply_cont, Apply_cont.free_names apply_cont
        | Never_returns ->
          (* The whole overapplication never returns, so this point is
             unreachable. *)
          Expr.create_invalid (Over_application_never_returns apply), NO.empty
      in
      let handler_expr =
        Let.create
          (Bound_pattern.singleton
             (Bound_var.create
                (Variable.create "unit" K.value)
                Flambda_debug_uid.none Name_mode.normal))
          (Named.create_prim
             (Unary (End_region { ghost = false }, Simple.var region))
             (Apply.dbg apply))
          ~body:
            (Let.create
               (Bound_pattern.singleton
                  (Bound_var.create
                     (Variable.create "unit" K.value)
                     Flambda_debug_uid.none Name_mode.normal))
               (Named.create_prim
                  (Unary (End_region { ghost = true }, Simple.var ghost_region))
                  (Apply.dbg apply))
               ~body:call_return_continuation
               ~free_names_of_body:(Known call_return_continuation_free_names)
            |> Expr.create_let)
          ~free_names_of_body:
            (Known
               (NO.remove_var call_return_continuation_free_names
                  ~var:ghost_region))
        |> Expr.create_let
      in
      let handler_expr_free_names =
        NO.add_variable call_return_continuation_free_names region
          Name_mode.normal
      in
      let handler =
        Continuation_handler.create
          (Bound_parameters.create over_application_results)
          ~handler:handler_expr
          ~free_names_of_handler:(Known handler_expr_free_names)
          ~is_exn_handler:false ~is_cold:false
      in
      Let_cont.create_non_liftable after_over_application handler
        ~body:(Expr.create_apply perform_over_application)
        ~free_names_of_body:(Known perform_over_application_free_names)
  in
  let after_full_application = Continuation.create () in
  let full_apply_result_arity =
    Code_metadata.result_arity callee's_code_metadata
  in
  let after_full_application_handler =
    if not (Flambda_arity.is_one_param_of_kind_value full_apply_result_arity)
    then
      let params =
        Bound_parameters.create
          (List.map
             (fun kind ->
               Bound_parameter.create
                 (Variable.create "over_app_result" (KS.kind kind))
                 kind Flambda_debug_uid.none)
             (Flambda_arity.unarize full_apply_result_arity))
      in
      Continuation_handler.create params
        ~handler:(Expr.create_invalid (Over_application_never_returns apply))
        ~free_names_of_handler:(Known Name_occurrences.empty)
        ~is_exn_handler:false ~is_cold:true
    else
      let func_param =
        BP.create func_var K.With_subkind.any_value func_var_duid
      in
      Continuation_handler.create
        (Bound_parameters.create [func_param])
        ~handler:perform_over_application
        ~free_names_of_handler:(Known perform_over_application_free_names)
        ~is_exn_handler:false ~is_cold:false
  in
  let full_apply =
    Apply.create ~callee:(Apply.callee apply)
      ~continuation:(Return after_full_application)
      (Apply.exn_continuation apply)
      ~args:first_args ~args_arity:callee's_params_arity
      ~return_arity:(Code_metadata.result_arity callee's_code_metadata)
      ~call_kind:(Call_kind.direct_function_call callee's_code_id)
      ~return_mode:inner_apply_alloc_mode (Apply.dbg apply)
      ~callsite_counter:(Apply.callsite_counter apply)
      ~inlined:(Apply.inlined apply)
      ~inlining_state:(Apply.inlining_state apply)
      ~probe:(Apply.probe apply) ~position:(Apply.position apply)
      ~yielding:(Apply.yielding apply)
      ~relative_history:(Apply.relative_history apply)
  in
  let both_applications =
    Let_cont.create_non_liftable after_full_application
      after_full_application_handler
      ~body:(Expr.create_apply full_apply)
      ~free_names_of_body:(Known (Apply.free_names full_apply))
  in
  match needs_region with
  | None -> both_applications
  | Some (region, ghost_region, _) ->
    let free_names_of_body =
      NO.union (Apply.free_names full_apply) perform_over_application_free_names
    in
    let region_duid = Flambda_debug_uid.none in
    let ghost_region_duid = Flambda_debug_uid.none in
    Let.create
      (Bound_pattern.singleton
         (Bound_var.create region region_duid Name_mode.normal))
      (Named.create_prim
         (Variadic (Begin_region { ghost = false }, []))
         (Apply.dbg apply))
      ~body:
        (Let.create
           (Bound_pattern.singleton
              (Bound_var.create ghost_region ghost_region_duid Name_mode.normal))
           (Named.create_prim
              (Variadic (Begin_region { ghost = false }, []))
              (Apply.dbg apply))
           ~body:both_applications
           ~free_names_of_body:(Known free_names_of_body)
        |> Expr.create_let)
      ~free_names_of_body:
        (Known (NO.remove_var free_names_of_body ~var:ghost_region))
    |> Expr.create_let

type apply_cont_context =
  | Apply_cont_expr
  | Switch_branch

let apply_cont_use_kind ~context apply_cont : Continuation_use_kind.t =
  let default : Continuation_use_kind.t =
    match context with
    | Apply_cont_expr -> Inlinable
    | Switch_branch -> Non_inlinable { escaping = false }
  in
  match Continuation.sort (AC.continuation apply_cont) with
  | Normal_or_exn -> (
    match Apply_cont.trap_action apply_cont with
    | None -> default
    | Some (Push _) -> Non_inlinable { escaping = false }
    | Some (Pop { raise_kind; _ }) -> (
      match raise_kind with
      | None | Some Regular | Some Reraise ->
        (* Until such time as we can manually add to the backtrace buffer, we
           only convert "raise_notrace" into jumps, except if debugging
           information generation is disabled. (This matches the handling at Cmm
           level; see [Cmm_helpers.raise_prim].)

           We set [escaping = true] for the cases we do not want to convert into
           jumps. *)
        if Flambda_features.debug ()
        then Non_inlinable { escaping = true }
        else Non_inlinable { escaping = false }
      | Some No_trace -> Non_inlinable { escaping = false }))
  | Return | Toplevel_return -> Non_inlinable { escaping = false }
  | Define_root_symbol ->
    assert (Option.is_none (Apply_cont.trap_action apply_cont));
    default

let clear_demoted_trap_action uacc apply_cont : AC.t =
  match AC.trap_action apply_cont with
  | None -> apply_cont
  | Some (Push { exn_handler } | Pop { exn_handler; _ }) ->
    if
      UE.mem_continuation (UA.uenv uacc) exn_handler
      && not (UA.is_demoted_exn_handler uacc exn_handler)
    then apply_cont
    else AC.clear_trap_action apply_cont

let patch_unused_exn_bucket uacc apply_cont =
  if AC.is_raise apply_cont
  then
    match AC.args apply_cont with
    | [] -> assert false
    | exn_value :: other_args ->
      (* Note: [exn_value_is_used] is a global property, not one local to the
         continuation specified by [apply_cont]. In the event of one exception
         value propagating to (say) two different exception continuations, where
         only one of them uses the value, it will still be passed to both
         continuations. However this should be fine as the value still needed to
         be allocated anyway and some value still has to be passed (because of
         the calling convention of exception continuations). *)
      let exn_value_is_used =
        Simple.pattern_match
          ~const:(fun _ -> true)
          ~name:(fun name ~coercion:_ ->
            Name.Set.mem name (UA.required_names uacc))
          exn_value
      in
      if exn_value_is_used
      then apply_cont
      else
        (* The raise argument must be present, if it is unused, we replace it by
           a dummy value to avoid keeping a useless value alive *)
        let dummy_value = Simple.const_zero (UE.machine_width (UA.uenv uacc)) in
        AC.update_args ~args:(dummy_value :: other_args) apply_cont
  else apply_cont

let clear_demoted_trap_action_and_patch_unused_exn_bucket uacc apply_cont =
  let apply_cont = clear_demoted_trap_action uacc apply_cont in
  patch_unused_exn_bucket uacc apply_cont

(* An array kind has a class without null, other than the class of tagged
   integers, when the element type of the array is not nullable, as for a
   [string array]. *)
let element_kind_of_made_array (element_kind : K.With_subkind.t) =
  match K.With_subkind.kind element_kind with
  | Value ->
    if
      Scannable.Class.is_tagged_int
        (K.With_subkind.scannable_class element_kind)
    then element_kind
    else
      K.With_subkind.of_value_subkind
        { (K.With_subkind.value_subkind element_kind) with null = true }
  | Naked_number _ | Region | Rec_info -> element_kind

(* The class of an access of class [cls] to an array whose elements are of class
   [element_cls]. If no value is of both classes, the array has no element. If
   the GC can ignore the values of both classes, they are the class of the
   access. Otherwise the class is unchanged: the same code is generated for all
   classes that the GC must scan. *)
let meet_element_classes cls ~element_cls : _ Or_bottom.t =
  let narrowed = Scannable.Class.glb cls element_cls in
  if Scannable.Class.equal narrowed Scannable.Class.bottom
  then Bottom
  else if Scannable.Class.is_gc_ignorable narrowed
  then Ok narrowed
  else Ok cls

let narrow_array_element_class (array_kind : P.Array_kind.t) cls : _ Or_bottom.t
    =
  match array_kind with
  | Values array_cls -> meet_element_classes cls ~element_cls:array_cls
  | Naked_floats | Naked_float32s | Naked_ints | Naked_int8s | Naked_int16s
  | Naked_int32s | Naked_int64s | Naked_nativeints | Naked_vec128s
  | Naked_vec256s | Naked_vec512s | Naked_masks | Unboxed_product _ ->
    Ok cls

(* Warning: This function relies on [T.meet_is_array_of_values], which gives the
   empty array the class that no value is in, for which [meet_element_classes]
   returns [Bottom]. So this function is only safe for operations that are
   invalid on empty arrays. [T.meet_is_non_empty_naked_number_array] also has
   the same restriction. *)
let specialise_array_kind dacc (array_kind : P.Array_kind.t) ~array_ty :
    _ Or_bottom.t =
  let typing_env = DA.typing_env dacc in
  let for_naked_number kind : _ Or_bottom.t =
    match T.meet_is_non_empty_naked_number_array kind typing_env array_ty with
    | Known_result () -> Ok array_kind
    | Need_meet -> Ok array_kind
    | Invalid -> Bottom
  in
  match array_kind with
  | Naked_floats -> for_naked_number Naked_float
  | Naked_float32s -> for_naked_number Naked_float32
  | Naked_ints -> for_naked_number Naked_immediate
  | Naked_int8s -> for_naked_number Naked_int8
  | Naked_int16s -> for_naked_number Naked_int16
  | Naked_int32s -> for_naked_number Naked_int32
  | Naked_int64s -> for_naked_number Naked_int64
  | Naked_nativeints -> for_naked_number Naked_nativeint
  | Naked_vec128s -> for_naked_number Naked_vec128
  | Naked_vec256s -> for_naked_number Naked_vec256
  | Naked_vec512s -> for_naked_number Naked_vec512
  | Naked_masks -> for_naked_number Naked_mask
  | Values cls -> (
    (* Try to specialize to the class of the elements. That class is taken on
       trust from the type of the array, which comes from the type under which
       the array was made or received, as the declared type of a scalar is
       trusted. An external declared as ["%identity"] that changes the element
       type of an array leaves no primitive, so an access through it uses the
       class of the array's own type: if it presents an [int array] as an array
       of strings, the result of a load is not a root for the GC and a store
       does not call [caml_modify]. [Obj.magic] is not affected, because it is
       [Opaque_identity], whose result has no known type. See
       [testsuite/tests/flambda2/array_class_identity_cast.ml]. *)
    match T.meet_is_array_of_values typing_env array_ty with
    | Invalid ->
      (* This includes a flat float array, which allows us to remove the
         branch. *)
      Bottom
    | Need_meet -> Ok array_kind
    | Known_result element_cls ->
      meet_element_classes cls ~element_cls
      |> Or_bottom.map ~f:(fun cls -> P.Array_kind.Values cls))
  | Unboxed_product _ ->
    (* No float array optimization here. We could potentially specialize the
       classes of the values, but not yet. *)
    Ok array_kind

let add_symbol_projection dacc ~projected_from projection ~projection_bound_to
    ~kind =
  if DE.at_unit_toplevel (DA.denv dacc)
  then dacc
  else
    let module SP = Symbol_projection in
    Simple.pattern_match' projected_from
      ~const:(fun _ -> dacc)
      ~symbol:(fun symbol_projected_from ~coercion:_ ->
        let proj = SP.create symbol_projected_from projection kind in
        let var = Bound_var.var projection_bound_to in
        DA.map_denv dacc ~f:(fun denv -> DE.add_symbol_projection denv var proj))
      ~var:(fun _ ~coercion:_ -> dacc)

let is_lifted_constant_used uacc body lifted_constant =
  let bound = LC.bound_static lifted_constant in
  let is_in_free_names =
    Name_occurrences.inter_domain_is_non_empty
      (Name_occurrences.with_only_names_and_code_ids_promoting_newer_version_of
         (RE.free_names body))
      (Bound_static.free_names bound)
  in
  let speculative_toplevel, keep_code_id, code_ids_live =
    match UA.reachable_code_ids uacc with
    | Unknown ->
      (* During speculative inlining at toplevel (which is the only situation
         where we can try to place lifted constants, and have an unknown
         reachable code ids), the Flow analysis does not keep the code ids (and
         other linked symbols) live, so we do the same here.

         CR gbury: this may result in under-estimating the cost of inlining at
         top-level because the increase in code size due to newly lifted
         constants will be under-estimated. *)
      true, false, false
    | Known { live_code_ids; ancestors_of_live_code_ids } ->
      (* We use ancestors of live code ids (which is a superset of live code
         ids) here so that even for code ids that we will delete, we include a
         binding, explicitly marking those code ids are deleted (rather than not
         having any binding for those). *)
      let disjoint_from_kept_code_ids =
        Code_id.Set.disjoint
          (Bound_static.code_being_defined bound)
          live_code_ids
      in
      let disjoint_from_ancestors =
        Code_id.Set.disjoint
          (Bound_static.code_being_defined bound)
          ancestors_of_live_code_ids
      in
      false, not disjoint_from_kept_code_ids, not disjoint_from_ancestors
  in
  let symbols_live =
    not
      (Name.Set.disjoint
         (Name.set_of_symbol_set (Bound_static.symbols_being_defined bound))
         (UA.required_names uacc))
  in
  (* Invariant check

     Note: During speculation at toplevel, we cannot check coherence between
     free names and data flow result, since data flow did not perform any
     meaningful analysis. *)
  if
    Flambda_features.check_light_invariants ()
    && is_in_free_names
    && (not (symbols_live || keep_code_id || code_ids_live))
    && not speculative_toplevel
  then
    Misc.fatal_errorf
      "Data flow analysis result (required_name + reachable code ids) should \
       be a superset of name_occurrences/free names.@\n\
       symbols_live: %b / keep_code_id: %b / code_ids_live: %b@\n\
       %a"
      symbols_live keep_code_id code_ids_live Lifted_constant.print
      lifted_constant;
  is_in_free_names || symbols_live || code_ids_live

let rec place_lifted_constants_if_used ~uacc ~body = function
  | [] -> body, uacc
  | lifted_constant :: other_lifted_constants ->
    let body, uacc =
      if is_lifted_constant_used uacc body lifted_constant
      then EB.create_let_symbols uacc lifted_constant ~body
      else body, uacc
    in
    place_lifted_constants_if_used ~uacc ~body other_lifted_constants

let place_required_lifted_constants ~bound_names body uacc =
  (* Determine which lifted constants need to be placed based on the names being
     bound. *)
  let uacc, lifted_constants_to_place =
    UA.pop_lifted_constants_for_placement ~bound_names uacc
  in
  place_lifted_constants_if_used ~uacc ~body lifted_constants_to_place

let place_all_remaining_lifted_constants expr uacc =
  let uacc, lifted_constants_to_place =
    UA.pop_all_remaining_lifted_constants_to_place uacc
  in
  place_lifted_constants_if_used ~uacc ~body:expr lifted_constants_to_place
