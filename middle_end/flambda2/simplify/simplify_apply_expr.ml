(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2020 OCamlPro SAS                                    *)
(*   Copyright 2014--2020 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Flambda.Import
open! Simplify_import

let fail_if_probe apply =
  match Apply.probe apply with
  | None -> ()
  | Some _ ->
    Misc.fatal_errorf
      "[Apply] terms with a [probe] (i.e. that call a tracing probe) must \
       always be direct applications of an OCaml function:@ %a"
      Apply.print apply

let record_free_names_of_apply_as_used0 apply ~use_id ~exn_cont_use_id data_flow
    =
  let data_flow =
    Flow.Acc.add_used_in_current_handler
      (Apply.free_names_without_exn_continuation apply)
      data_flow
  in
  let exn_cont = Apply.exn_continuation apply in
  let result_cont =
    match Apply.continuation apply, use_id with
    | Never_returns, None -> None
    | Return k, Some use_id -> Some (use_id, k)
    | Never_returns, Some _ | Return _, None -> assert false
  in
  Flow.Acc.add_apply_conts
    ~exn_cont:(exn_cont_use_id, exn_cont)
    ~result_cont ~result_arity:(Apply.return_arity apply) data_flow

let record_free_names_of_apply_as_used dacc ~use_id ~exn_cont_use_id apply =
  DA.map_flow_acc dacc
    ~f:(record_free_names_of_apply_as_used0 ~use_id ~exn_cont_use_id apply)

let loopify_decision_for_call dacc apply =
  let denv = DA.denv dacc in
  if Are_rebuilding_terms.do_not_rebuild_terms (DE.are_rebuilding_terms denv)
  then
    (* During speculative inlining, we are only rebuilding the inlined body, and
       in particular we run the Flow Analysis on just the inlined body. The Flow
       Analysis assumes that it sees all of the code being simplified, which is
       usually true for inlined body since (apart from the return and exn
       continuations which are treated separately) they are closed. However this
       is not true for a function being loopified since an apply_expr can be
       turned into an apply_cont pointing to the `self` continuation, which is
       missing from the Flow Accumulator. Therefore, during speculative inlining
       (and thus when we are not rebuilding terms), we disable loopification.

       CR gbury: even if we do not perform the loopification during speculative
       inlining, we actually do it when rebuilding the term for real. We could
       continue to not loopify during speculation, but nevertheless try and
       count the benefit of the loopification (but it may be a bit hack-ish). *)
    Loopify_state.do_not_loopify
  else
    match DE.closure_info denv with
    | Not_in_a_closure | In_a_set_of_closures_but_not_yet_in_a_specific_closure
      ->
      Loopify_state.do_not_loopify
    | Closure { return_continuation; exn_continuation; my_closure; _ } -> (
      let tenv = DE.typing_env denv in
      let[@inline always] canon simple =
        Simple.without_coercion (TE.get_canonical_simple_exn tenv simple)
      in
      match Apply.callee apply with
      | None -> Loopify_state.do_not_loopify
      | Some callee ->
        if
          Simple.equal (canon (Simple.var my_closure)) (canon callee)
          && (match Apply.continuation apply with
            | Never_returns ->
              (* If we never return, then this call is a tail-call *)
              true
            | Return apply_return_continuation ->
              Continuation.equal apply_return_continuation return_continuation)
          && Exn_continuation.equal
               (Apply.exn_continuation apply)
               (Exn_continuation.create ~exn_handler:exn_continuation
                  ~extra_args:[])
        then DE.loopify_state denv
        else Loopify_state.do_not_loopify)

let simplify_self_tail_call dacc apply self_cont ~down_to_up =
  Simplify_apply_cont_expr.simplify_apply_cont dacc
    (Apply_cont_expr.create self_cont ~args:(Apply.args apply)
       ~dbg:(Apply.dbg apply))
    ~down_to_up

let simplify_direct_tuple_application ~simplify_expr dacc apply
    ~callee's_code_id ~callee's_code_metadata ~down_to_up =
  let dbg = Apply.dbg apply in
  let tuple_size =
    (* The code for the function being applied has exactly as many parameters as
       there are components of the tuple (which is the first element of
       [Apply.args apply]). The components must be of kind [Value] due to the
       check in [transl_tupled_function] and therefore cannot be unboxed
       products themselves. *)
    Flambda_arity.cardinal_unarized
      (Code_metadata.params_arity callee's_code_metadata)
  in
  (* Split the tuple argument from any over application arguments *)
  let tuple_arg, over_application_args =
    match Apply.args apply with
    | tuple :: others -> tuple, others
    | _ ->
      Misc.fatal_errorf "Empty argument list for direct tuple application:@ %a"
        Apply.print apply
  in
  (* Create the list of variables and projections *)
  let vars_and_fields =
    List.init tuple_size (fun field ->
        ( Variable.create "tuple_field" K.value,
          Flambda_debug_uid.none,
          (* This internally created variable does not get a
             [Flambda_debug_uid.t]. *)
          (* CR sspies: Consider introducing a phantom let for it in the future
             to improve the debug information. *)
          Simplify_common.project_tuple
            ~machine_width:(DE.machine_width (DA.denv dacc))
            ~dbg ~size:tuple_size ~field tuple_arg ))
  in
  (* Construct the arities for the tuple and any over application arguments *)
  let args_arity =
    let tuple_arity =
      Flambda_arity.create_singletons
        (List.init tuple_size (fun _ -> K.With_subkind.any_value))
    in
    let over_application_arity =
      (* Any over application might involve complex arities. *)
      Flambda_arity.partially_apply (Apply.args_arity apply)
        ~num_non_unarized_params_provided:1
    in
    Flambda_arity.concat tuple_arity over_application_arity
  in
  (* Change the application to operate on the fields of the tuple *)
  let apply =
    Apply.with_args apply
      (List.map (fun (v, _, _) -> Simple.var v) vars_and_fields
      @ over_application_args)
      ~args_arity
  in
  (* Immediately simplify over_applications to avoid having direct applications
     with the wrong arity. *)
  let apply_expr =
    match over_application_args with
    | [] -> Expr.create_apply apply
    | _ ->
      (* [apply] already got a correct relative_history and
         [split_direct_over_application] infers the relative history from the
         one on [apply] so there's nothing to do here. *)
      Simplify_common.split_direct_over_application apply ~callee's_code_id
        ~callee's_code_metadata
  in
  (* Insert the projections and simplify the new expression, to allow field
     projections to be simplified, and over-application/full_application
     optimizations *)
  let expr =
    List.fold_right
      (fun (v, v_duid, defining_expr) body ->
        let var_bind = Bound_var.create v v_duid Name_mode.normal in
        Let.create
          (Bound_pattern.singleton var_bind)
          defining_expr ~body ~free_names_of_body:Unknown
        |> Expr.create_let)
      vars_and_fields apply_expr
  in
  simplify_expr dacc expr ~down_to_up

let direct_call_benefit ~(original_call : Call_kind.Function_call.t)
    ~callee's_code_metadata =
  match original_call with
  | Indirect_unknown_arity | Indirect_known_arity _ ->
    Some Removed_operations.direct_call_of_indirect
  | Direct old_code_id ->
    let code_id = Code_metadata.code_id callee's_code_metadata in
    if Code_id.equal code_id old_code_id
    then None
    else
      (* CR pchambart: this is not really a removed operation, but we reuse that
         mechanism for tracking this. At some point we will want to track the
         difference in benefit between the original and the updated code_id *)
      Some Removed_operations.updated_direct_call

let update_direct_call_benefit expr ~original_call ~callee's_code_metadata =
  match direct_call_benefit ~original_call ~callee's_code_metadata with
  | None -> expr
  | Some operation -> SE.notify_removed ~operation expr

(* Credit the speculative inlining budget, if any, for operations removed on the
   way down. The corresponding [SE.notify_removed] still determines the cost
   metrics of the rebuilt expression. *)
let charge_removed_operation dacc operation =
  DA.charge_speculative_inlining_budget dacc
    (Cost_metrics.notify_removed ~operation Cost_metrics.zero)

let charge_direct_call_benefit dacc ~original_call ~callee's_code_metadata =
  match direct_call_benefit ~original_call ~callee's_code_metadata with
  | None -> dacc
  | Some operation -> charge_removed_operation dacc operation

let charge_direct_call_of_indirect dacc
    ~(original_call : Call_kind.Function_call.t) =
  match original_call with
  | Direct _ -> dacc
  | Indirect_known_arity _ | Indirect_unknown_arity ->
    charge_removed_operation dacc Removed_operations.direct_call_of_indirect

let rebuild_apply
    ({ apply; use_id; exn_cont_use_id; result_arity; is_cold } :
      SE.simplified_apply) uacc ~after_rebuild =
  let apply =
    Simplify_common.update_exn_continuation_extra_args uacc ~exn_cont_use_id
      apply
  in
  let erase_callee = false in
  (* CR ncourant: find out how we can erase the callee in simplify mode and
      still update to newer code pointers after resimplification. *)
  (* let erase_callee =
    *   match Apply.callee apply with
    *   | None -> false
    *   | Some callee ->
    *     Simple.is_symbol callee
    *     && not (Code_metadata.is_my_closure_used callee's_code_metadata)
    * in *)
  let apply = if erase_callee then Apply.erase_callee apply else apply in
  let expr =
    EB.rewrite_fixed_arity_apply uacc ~use_id ~is_cold
      (Flambda_arity.unarize_t result_arity)
      apply
  in
  after_rebuild expr uacc

type inlining_decision =
  | Do_not_inline of { erase_attribute : bool }
  | Inline of
      { dacc : DA.t;
        inlined : Expr.t;
        leaving_speculative_region : bool
      }

(* When [Flambda_features.Inlining.speculative_inlining_budget] is enabled, a
   speculative inlining whose call site is not already inside a
   speculatively-inlined body opens a "region" whose budget is
   [-flambda2-speculative-inlining-budget-size] or, by default, the inlining
   threshold. The cost of the code produced inside the region is charged against
   the budget as the downwards traversal proceeds (see [Simplify_expr] and
   [Simplify_let_expr]), and speculations inside the region are limited to the
   remaining budget (see [Call_site_inlining_decision]). *)
let enter_inlined_body_for_speculative_inlining_budget dacc decision =
  let dacc = charge_removed_operation dacc Removed_operations.call in
  if not (Flambda_features.Inlining.speculative_inlining_budget ())
  then dacc, false
  else
    match
      ( DA.speculative_inlining_budget dacc,
        Call_site_inlining_decision_type.speculative_inlining_cost_and_threshold
          decision )
    with
    | Not_in_speculative_region, Some (_evaluated_to, threshold) ->
      let budget =
        let size =
          Flambda_features.Inlining.speculative_inlining_budget_size ()
        in
        if Float.compare size 0. > 0 then size else threshold
      in
      DA.enter_speculative_region dacc ~budget, true
    | (Not_in_speculative_region | Remaining _ | Exhausted), _ -> dacc, false

(* CR vlaviron: fetch [params_arity], [result_arity] and [result_types] from
   [callee's_code_metadata] to prevent using the wrong one by mistake *)
let simplify_direct_full_application ~simplify_expr ~rebuild_expr dacc apply
    function_type ~params_arity ~result_arity
    ~(result_types : _ Or_unknown_or_bottom.t) ~down_to_up
    ~(original_call : Call_kind.Function_call.t) ~callee's_code_metadata
    ~inlined_forwarded_from =
  let dacc =
    charge_direct_call_benefit dacc ~original_call ~callee's_code_metadata
  in
  let inlined =
    match function_type with
    | None ->
      (* No rec info available, prevent inlining to avoid problems *)
      Do_not_inline { erase_attribute = false }
    | Some function_type -> (
      let decision =
        Call_site_inlining_decision.make_decision dacc ~simplify_expr
          ~rebuild_expr ~apply ~function_type ~return_arity:result_arity
      in
      let unrolling_depth =
        Simplify_rec_info_expr.known_remaining_unrolling_depth dacc
          (Call_site_inlining_decision.get_rec_info dacc ~function_type)
      in
      if
        Are_rebuilding_terms.do_rebuild_terms
          (DE.are_rebuilding_terms (DA.denv dacc))
      then
        Inlining_report.record_decision_at_call_site_for_known_function
          ~pass:Inlining_report.Pass.Before_simplify ~unrolling_depth
          ~callee:(Code_metadata.absolute_history callee's_code_metadata)
          ~tracker:(DE.inlining_history_tracker (DA.denv dacc))
          ~are_rebuilding_terms:(DA.are_rebuilding_terms dacc)
          ~apply ~inlined_forwarded_from decision;
      match Call_site_inlining_decision_type.can_inline decision with
      | Do_not_inline { erase_attribute_if_ignored } ->
        Do_not_inline { erase_attribute = erase_attribute_if_ignored }
      | Inline { unroll_to; was_inline_always } ->
        let dacc =
          DA.map_denv dacc ~f:(DE.record_inlining_decision ~apply decision)
        in
        let dacc, inlined =
          Inlining_transforms.inline dacc ~apply ~unroll_to ~was_inline_always
            function_type
        in
        let dacc, leaving_speculative_region =
          enter_inlined_body_for_speculative_inlining_budget dacc decision
        in
        Inline { dacc; inlined; leaving_speculative_region })
  in
  match inlined with
  | Inline { dacc; inlined; leaving_speculative_region } ->
    let is_cold = Code_metadata.cold callee's_code_metadata in
    let down_to_up dacc simplified_body =
      let dacc =
        if leaving_speculative_region
        then DA.with_speculative_inlining_budget dacc Not_in_speculative_region
        else dacc
      in
      let simplified_body =
        update_direct_call_benefit simplified_body ~original_call
          ~callee's_code_metadata
      in
      let simplified_body =
        SE.notify_removed ~operation:Removed_operations.call simplified_body
      in
      let simplified_body =
        if is_cold then SE.mark_as_cold simplified_body else simplified_body
      in
      down_to_up dacc simplified_body
    in
    simplify_expr dacc inlined ~down_to_up
  | Do_not_inline { erase_attribute } -> (
    let apply =
      let inlined : Inlined_attribute.t =
        if erase_attribute
        then Default_inlined
        else
          Inlined_attribute.with_use_info (Apply.inlined apply)
            Unused_because_of_call_site_decision
      in
      Apply.with_inlined_attribute apply inlined
    in
    match loopify_decision_for_call dacc apply with
    | Loopify self_cont ->
      simplify_self_tail_call dacc apply self_cont ~down_to_up
    | Do_not_loopify ->
      let dacc, use_id, result_continuation =
        let result_continuation = Apply.continuation apply in
        match result_continuation, result_types with
        | Never_returns, (Unknown | Bottom | Ok _) | Return _, Bottom ->
          dacc, None, Apply.Result_continuation.Never_returns
        | Return apply_return_continuation, Unknown ->
          let env_at_use = DA.denv dacc in
          let env_at_use =
            if Code_metadata.cold callee's_code_metadata
            then DE.mark_as_cold env_at_use
            else env_at_use
          in
          let dacc, use_id =
            DA.record_continuation_use dacc apply_return_continuation
              (Non_inlinable { escaping = true })
              ~env_at_use
              ~arg_types:
                (T.unknown_types_from_arity result_arity
                   ~alloc_mode:
                     (Apply.return_mode apply
                    |> Alloc_mode.For_applications.as_type)
                   ~machine_width:(DE.machine_width (DA.denv dacc)))
          in
          dacc, Some use_id, result_continuation
        | Return apply_return_continuation, Ok result_types ->
          Result_types.pattern_match result_types
            ~f:(fun ~params ~results env_extension ->
              if
                Flambda_arity.cardinal_unarized params_arity
                <> Bound_parameters.cardinal params
              then
                Misc.fatal_errorf
                  "Params arity %a does not match up with params in the result \
                   types structure:@ %a@ for application:@ %a"
                  Flambda_arity.print params_arity Result_types.print
                  result_types Apply.print apply;
              if
                Flambda_arity.cardinal_unarized result_arity
                <> Bound_parameters.cardinal results
              then
                Misc.fatal_errorf
                  "Result arity %a does not match up with the result types \
                   structure:@ %a@ for application:@ %a"
                  Flambda_arity.print params_arity Result_types.print
                  result_types Apply.print apply;
              let denv = DA.denv dacc in
              let denv =
                DE.add_parameters_with_unknown_types ~extra:false
                  ~name_mode:Name_mode.in_types denv params
              in
              let params = Bound_parameters.to_list params in
              let results = Bound_parameters.to_list results in
              let denv =
                let args = Apply.args apply in
                assert (List.compare_lengths params args = 0);
                List.fold_left2
                  (fun denv param arg ->
                    DE.add_equation_on_variable denv (BP.var param)
                      (T.alias_type_of
                         (K.With_subkind.kind (BP.kind param))
                         arg))
                  denv params args
              in
              let result_arity = Flambda_arity.unarize result_arity in
              let denv =
                List.fold_left2
                  (fun denv kind result ->
                    let result_var, result_uid = BP.var_and_uid result in
                    DE.add_variable denv
                      (VB.create result_var result_uid NM.in_types)
                      (T.unknown_with_subkind kind
                         ~alloc_mode:
                           (Apply.return_mode apply
                          |> Alloc_mode.For_applications.as_type)
                         ~machine_width:(DE.machine_width denv)))
                  denv result_arity results
              in
              let denv = DE.extend_typing_environment denv env_extension in
              (* Note: the result types of the application will go into a meet
                 with the kind information on the parameter(s) of the return
                 continuation (just like the normal [Apply_cont] case where the
                 meet is only done upon reaching the handler). *)
              let arg_types =
                List.map2
                  (fun kind result_var ->
                    T.alias_type_of (K.With_subkind.kind kind)
                      (BP.simple result_var))
                  result_arity results
              in
              let env_at_use =
                if Code_metadata.cold callee's_code_metadata
                then DE.mark_as_cold denv
                else denv
              in
              let dacc, use_id =
                DA.record_continuation_use dacc apply_return_continuation
                  (Non_inlinable { escaping = true })
                  ~env_at_use ~arg_types
              in
              dacc, Some use_id, result_continuation)
      in
      let env_at_use = DA.denv dacc in
      let env_at_use =
        if Code_metadata.cold callee's_code_metadata
        then DE.mark_as_cold env_at_use
        else env_at_use
      in
      let dacc, exn_cont_use_id =
        DA.record_continuation_use dacc
          (Exn_continuation.exn_handler (Apply.exn_continuation apply))
          (Non_inlinable { escaping = true })
          ~env_at_use
          ~arg_types:
            (T.unknown_types_from_arity
               (Exn_continuation.arity (Apply.exn_continuation apply))
               ~machine_width:(DE.machine_width (DA.denv dacc)))
      in
      let apply = Apply.with_continuation apply result_continuation in
      let dacc =
        record_free_names_of_apply_as_used dacc ~use_id ~exn_cont_use_id apply
      in
      let expr =
        (* CR-someday bclement: it's not clear that either of the [result_arity]
           from the callee's code metadata or the [apply]'s [return_arity] is
           more precise than the other, but it would be better to be consistent
           and use the same one everywhere. *)
        SE.simplified_apply apply ~use_id ~exn_cont_use_id ~result_arity
          ~is_cold:(Code_metadata.cold callee's_code_metadata)
      in
      let expr =
        update_direct_call_benefit expr ~original_call ~callee's_code_metadata
      in
      down_to_up dacc expr)

(* CR mshinwell: need to work out what to do for local alloc transformations
   when there are zero args. *)

let simplify_direct_partial_application ~simplify_expr dacc apply
    ~callee's_code_id ~callee's_code_metadata ~callee's_function_slot
    ~param_arity ~param_modes ~args_arity ~result_arity ~recursive ~down_to_up
    ~original_call ~(closure_alloc_mode_from_type : Alloc_mode.For_types.t)
    ~first_complex_local_param =
  (* Partial-applications are converted in full applications. Let's assume that
     [foo] takes 6 arguments. Then [foo a b c] gets transformed into:

     let foo_partial x y z = foo a b c x y z in foo_partial

     The call to [foo] as an empty relative history as it was defined right
     after [foo_partial]. The definition of [foo_partial] will inherit the
     relative history of the original code. *)
  (* For simplicity, we disallow [@inline] attributes on partial applications.
     The user may always write an explicit wrapper instead with such an
     attribute. *)
  (* CR-someday mshinwell: Pierre noted that we might like a function to be
     inlined when applied to its first set of arguments, e.g. for some kind of
     type class like thing. *)
  fail_if_probe apply;
  let args = Apply.args apply in
  let dbg = Apply.dbg apply in
  let apply_continuation =
    match Apply.continuation apply with
    | Never_returns ->
      Misc.fatal_error
        "cannot simplify a partial application that never returns"
    | Return continuation -> continuation
  in
  (match Apply.inlined apply with
  | Always_inlined _ | Never_inlined ->
    Location.prerr_warning
      (Debuginfo.to_location dbg)
      (Warnings.Inlining_impossible
         Inlining_helpers.(inlined_attribute_on_partial_application_msg Inlined))
  | Unroll _ ->
    Location.prerr_warning
      (Debuginfo.to_location dbg)
      (Warnings.Inlining_impossible
         Inlining_helpers.(
           inlined_attribute_on_partial_application_msg Unrolled))
  | Default_inlined | Hint_inlined | Forward_inlined -> ());
  let num_non_unarized_params = Flambda_arity.num_params param_arity in
  let num_non_unarized_args = Flambda_arity.num_params args_arity in
  assert (num_non_unarized_params > num_non_unarized_args);
  let remaining_param_arity =
    Flambda_arity.partially_apply param_arity
      ~num_non_unarized_params_provided:num_non_unarized_args
  in
  let applied_unarized_args, _ =
    Misc.Stdlib.List.map2_prefix
      (fun arg kind -> arg, kind)
      args
      (Flambda_arity.unarize param_arity)
  in
  let wrapper_var = Variable.create "partial_app" K.value in
  let wrapper_var_duid = Flambda_debug_uid.none in
  let compilation_unit = Current_unit.get_cu_exn () in
  (* CR ncourant: it would be good to share that computation with the other
     places the function_slot_size is computed *)
  let wrapper_function_slot =
    Function_slot.create compilation_unit ~name:"partial_app_closure"
      ~size:
        (Function_slot.size_from_arity
           ~num_complex_params:(num_non_unarized_params - num_non_unarized_args)
           ~is_tupled:false)
  in
  (* The allocation mode of the closure is directly determined by
     [first_complex_local_param]. We check that it is consistent with the
     return_mode of the application *)
  let new_closure_alloc_mode_and_first_complex_local_param : _ Or_bottom.t =
    match (first_complex_local_param : First_complex_local_param.t) with
    | Index index when num_non_unarized_args <= index ->
      (* At this point, we *have* to allocate the closure on the heap, even if
         the return_mode of the application was maybe_alloc_stack. Indeed,
         consider a three-argument function, of type [string -> string -> string
         -> string], coerced to [string -> local_ t] where [type t = string ->
         string -> string].

         If we apply this function twice to single arguments, the first
         application will have a maybe_alloc_stack return_mode. However, the
         second application has a not_alloc_stack return_mode, and contains a
         reference to the partial closure made by the first application. Due to
         this, the first application must have a closure allocated on the heap
         as well, even though it was with a maybe_alloc_stack return_mode. *)
      let alloc_region =
        match Apply_expr.return_mode apply with
        | Not_alloc_stack { alloc_region }
        | Maybe_alloc_stack { alloc_region; _ } ->
          alloc_region
      in
      Ok
        ( Alloc_mode.For_allocations.heap ~alloc_region,
          First_complex_local_param.Index (index - num_non_unarized_args) )
    | Index _ -> (
      match Apply_expr.return_mode apply with
      | Not_alloc_stack _ ->
        (* This can happen in dead GADT match cases. *) Bottom
      | Maybe_alloc_stack { alloc_region; region; _ } ->
        Ok
          ( Alloc_mode.For_allocations.local ~alloc_region ~region,
            First_complex_local_param.Index 0 ))
    | Never_partially_applied ->
      Misc.fatal_errorf
        "Partial application of %a, whose code metadata states that it is \
         never partially applied"
        Apply.print apply
  in
  let expr, dacc =
    match new_closure_alloc_mode_and_first_complex_local_param with
    | Bottom ->
      ( Expr.create_invalid
          (Partial_application_mode_mismatch (apply, callee's_code_metadata)),
        dacc )
    | Ok (new_closure_alloc_mode, first_complex_local_param) ->
      (match closure_alloc_mode_from_type with
      | Heap_or_local -> ()
      | Heap -> ()
      | Local -> (
        match (new_closure_alloc_mode : Alloc_mode.For_allocations.t) with
        | Local _ -> ()
        | Heap _ ->
          Misc.fatal_errorf
            "New closure alloc mode cannot be [Not_alloc_stack] when existing \
             closure alloc mode is [Local]: direct partial application:@ %a"
            Apply.print apply));
      let result_mode = Code_metadata.result_mode callee's_code_metadata in
      let wrapper_taking_remaining_args, wrapper_alloc_mode, dacc, code_id, code
          =
        let return_continuation = Continuation.create ~sort:Return () in
        let remaining_params =
          List.map
            (fun kind ->
              let param = Variable.create "param" (KS.kind kind) in
              let param_duid = Flambda_debug_uid.none in
              Bound_parameter.create param kind param_duid)
            (Flambda_arity.unarize remaining_param_arity)
          |> Bound_parameters.create
        in
        let _, remaining_params_alloc_modes =
          Misc.Stdlib.List.split_at (List.length args) param_modes
        in
        let open struct
          (* An argument or the callee, with information about its entry in the
             closure, if any. If the argument is a constant or uncoerced symbol,
             we don't need to put it in the closure. *)
          (* CR-someday lmaurer: Also allow coerced symbols to be left out of
             the closure. Would require putting any depth variables in the
             closure, which is desirable but currently not possible. This
             workaround - binding the coerced symbol in the closure - wastes a
             bit of memory, and it has the effect of turning the callee from a
             symbol into a variable. Fortunately, the reconstituted [Apply_expr]
             should retain the original call kind, so it will remain a direct
             call. *)
          type applied_value =
            | Const of Reg_width_const.t
            | Symbol of Symbol.t
            | In_closure of
                { var : Variable.t;
                  (* name to bind to projected variable *)
                  value : Simple.t;
                  (* value to store in closure *)
                  value_slot : Value_slot.t
                }
        end in
        let mk_value_slot kind =
          let is_always_immediate =
            match[@ocaml.warning "-4"]
              K.With_subkind.non_null_value_subkind kind
            with
            | Tagged_immediate -> true
            | _ -> false
          in
          Value_slot.create compilation_unit ~name:"arg" ~is_always_immediate
            (K.With_subkind.kind kind)
        in
        let applied_value (value, kind) =
          Simple.pattern_match' value
            ~const:(fun const -> Const const)
            ~symbol:(fun symbol ~coercion ->
              if Coercion.is_id coercion
              then Symbol symbol
              else
                let var = Variable.create "symbol" K.value in
                if not (K.equal (K.With_subkind.kind kind) K.value)
                then
                  Misc.fatal_errorf
                    "Simple %a which is a symbol should be of kind Value"
                    Simple.print value;
                In_closure { var; value; value_slot = mk_value_slot kind })
            ~var:(fun var ~coercion:_ ->
              In_closure { var; value; value_slot = mk_value_slot kind })
        in
        let applied_callee =
          match Apply.callee apply with
          | None -> None
          | Some callee ->
            Some (applied_value (callee, K.With_subkind.any_value))
        in
        let applied_unarized_args =
          List.map applied_value applied_unarized_args
        in
        let applied_values =
          match applied_callee with
          | None -> applied_unarized_args
          | Some applied_callee -> applied_callee :: applied_unarized_args
        in
        let contains_no_escaping_local_allocs =
          match result_mode with
          | Not_alloc_stack -> true
          | Maybe_alloc_stack -> false
        in
        let my_closure = Variable.create "my_closure" K.value in
        let my_alloc_mode =
          if contains_no_escaping_local_allocs
          then
            Alloc_mode.For_applications.not_alloc_stack
              ~alloc_region:(Variable.create "my_alloc_region" K.region)
          else
            Alloc_mode.For_applications.maybe_alloc_stack
              ~alloc_region:(Variable.create "my_alloc_region" K.region)
              ~region:(Variable.create "my_region" K.region)
              ~ghost_region:(Variable.create "my_ghost_region" K.region)
        in
        let my_depth = Variable.create "my_depth" K.rec_info in
        let exn_continuation =
          Apply.exn_continuation apply |> Exn_continuation.without_extra_args
        in
        let call_kind = Call_kind.direct_function_call callee's_code_id in
        let body, cost_metrics_of_body, free_names =
          (* [free_names] is going to be the free names of the whole resulting
             function params and body (i.e. as seen from outside the lambda). *)
          let arg = function
            | Const const -> Simple.const const
            | Symbol symbol -> Simple.symbol symbol
            | In_closure { var; _ } -> Simple.var var
          in
          let callee = Option.map arg applied_callee in
          let args =
            List.map arg applied_unarized_args
            @ Bound_parameters.simples remaining_params
          in
          let inlined = Inlined_attribute.forward_inlined () in
          (* The full application also receives the remaining parameters, which
             may be yielding even if the partial application itself cannot
             yield. *)
          let full_application =
            Apply.create ~callee ~continuation:(Return return_continuation)
              exn_continuation ~args ~args_arity:param_arity
              ~return_arity:result_arity ~call_kind ~return_mode:my_alloc_mode
              dbg
              (* This is the call to the callee made by the source partial
                 application, so it carries that application's counter. *)
              ~callsite_counter:(Apply.callsite_counter apply)
              ~inlined
              ~inlining_state:(Apply.inlining_state apply)
              ~position:Normal ~probe:None ~yielding:May_yield
              ~relative_history:Inlining_history.Relative.empty
          in
          let cost_metrics =
            Cost_metrics.from_size
              (Code_size.apply ~is_tail:false full_application)
          in
          List.fold_left
            (fun (expr, cost_metrics, free_names) applied_value ->
              match applied_value with
              | Const _ | Symbol _ -> expr, cost_metrics, free_names
              | In_closure { var; value_slot; value = _ } ->
                let arg =
                  VB.create var Flambda_debug_uid.none
                    (* CR sspies: In the future, try improving the debugging UID
                       propagation here if possible. *)
                    Name_mode.normal
                in
                let prim =
                  P.Unary
                    ( Project_value_slot
                        { project_from = wrapper_function_slot; value_slot },
                      Simple.var my_closure )
                in
                let machine_width = DE.machine_width (DA.denv dacc) in
                let cost_metrics_of_defining_expr =
                  Cost_metrics.from_size (Code_size.prim ~machine_width prim)
                in
                let free_names =
                  NO.add_value_slot_in_projection free_names value_slot
                    NM.normal
                in
                let expr =
                  Let.create
                    (Bound_pattern.singleton arg)
                    (Named.create_prim prim dbg)
                    ~body:expr ~free_names_of_body:Unknown
                  |> Expr.create_let
                in
                ( expr,
                  Cost_metrics.seq
                    (Cost_metrics.increase_due_to_let_expr ~is_phantom:false
                       ~cost_metrics_of_defining_expr)
                    cost_metrics,
                  free_names ))
            ( Expr.create_apply full_application,
              cost_metrics,
              Apply.free_names full_application
              |> NO.without_names_or_continuations )
            (List.rev applied_values)
        in
        let params_and_body =
          (* Note that [exn_continuation] has no extra args -- see above. *)
          Function_params_and_body.create ~return_continuation
            ~exn_continuation:(Exn_continuation.exn_handler exn_continuation)
            remaining_params ~body ~my_closure ~my_alloc_mode ~my_depth
            ~free_names_of_body:Unknown
        in
        let name =
          Function_slot.to_string callee's_function_slot ^ "_partial"
        in
        let absolute_history, relative_history =
          DE.inlining_history_tracker (DA.denv dacc)
          |> Inlining_history.Tracker.fundecl
               ~function_relative_history:Inlining_history.Relative.empty ~dbg
               ~name
        in
        let code_id =
          (* [name] is derived from the callee's function slot rather than the
             wrapper's own, so no slot stamp is recorded here. *)
          Code_id.create ~name ~slot_stamp:None ~debug:dbg
            (Current_unit.get_cu_exn ())
        in
        (* We could create better result types by combining the types for the
           first arguments with the result types from the called function.
           However given that stubs are supposed to be inlined, and the inner
           full application will come with the expected result types, it's not
           going to be particularly useful. *)
        let code : Static_const_or_code.t =
          let code =
            Code.create code_id ~params_and_body
              ~free_names_of_params_and_body:free_names ~newer_version_of:None
              ~params_arity:remaining_param_arity
              ~param_modes:remaining_params_alloc_modes
              ~first_complex_local_param ~result_arity ~result_types:Unknown
              ~result_mode ~stub:true ~inline:Default_inline
              ~poll_attribute:Default ~regalloc_attribute:Default_regalloc
              ~regalloc_param_attribute:Default_regalloc_params
              ~zero_alloc_attribute:Zero_alloc_attribute.Default_zero_alloc
              ~cold:false ~is_a_functor:false ~is_opaque:false ~recursive
              ~cost_metrics:cost_metrics_of_body
              ~inlining_arguments:(DE.inlining_arguments (DA.denv dacc))
              ~dbg
              ~fdo_entry_annotation:Fdo_annotation.With_body_hash.empty
                (* The eta-expanded function doesn't exist in the source, so
                   shouldn't have counters. *)
              ~is_tupled:false
              ~is_my_closure_used:
                (Function_params_and_body.is_my_closure_used params_and_body)
              ~inlining_decision:Stub ~absolute_history ~relative_history
              ~loopify:Never_loopify
          in
          Static_const_or_code.create_code code
        in
        let function_decls =
          Function_declarations.create
            (Function_slot.Lmap.singleton wrapper_function_slot
               (Code_id { code_id; only_full_applications = false }
                 : Function_declarations.code_id_in_function_declaration))
        in
        let value_slots =
          List.filter_map
            (fun value ->
              match value with
              | Const _ | Symbol _ -> None
              | In_closure { value_slot; value; var = _ } ->
                Some (value_slot, value))
            applied_values
          |> Value_slot.Map.of_list
        in
        ( Set_of_closures.create ~value_slots ~dbg function_decls,
          new_closure_alloc_mode,
          dacc,
          code_id,
          code )
      in
      let apply_cont =
        Apply_cont.create apply_continuation ~args:[Simple.var wrapper_var] ~dbg
      in
      let expr =
        let wrapper_var =
          VB.create wrapper_var wrapper_var_duid Name_mode.normal
        in
        let bound_vars = [wrapper_var] in
        let bound = Bound_pattern.set_of_closures bound_vars in
        let body =
          Let.create bound
            (Named.create_set_of_closures ~alloc_mode:wrapper_alloc_mode
               wrapper_taking_remaining_args)
            ~body:(Expr.create_apply_cont apply_cont)
            ~free_names_of_body:Unknown
          |> Expr.create_let
        in
        let bound_static =
          Bound_static.singleton (Bound_static.Pattern.code code_id)
        in
        let static_consts = Static_const_group.create [code] in
        (* Since we are only generating a "let code" binding and not a "let
           symbol", it doesn't matter if we are not at toplevel. *)
        Let.create
          (Bound_pattern.static bound_static)
          (Named.create_static_consts static_consts)
          ~body ~free_names_of_body:Unknown
        |> Expr.create_let
      in
      expr, dacc
  in
  let down_to_up dacc expr =
    let expr =
      match (original_call : Call_kind.Function_call.t) with
      | Direct _ -> expr
      | Indirect_known_arity _ | Indirect_unknown_arity ->
        SE.notify_removed ~operation:Removed_operations.direct_call_of_indirect
          expr
    in
    (* Increase the counter of calls as the apply has been replaced by an
       allocation of the partial set of closures. *)
    let expr = SE.notify_removed ~operation:Removed_operations.call expr in
    down_to_up dacc expr
  in
  let dacc =
    charge_removed_operation
      (charge_direct_call_of_indirect dacc ~original_call)
      Removed_operations.call
  in
  simplify_expr dacc expr ~down_to_up

let simplify_direct_over_application ~simplify_expr dacc apply ~down_to_up
    ~(original_call : Call_kind.Function_call.t) ~callee's_code_id
    ~callee's_code_metadata =
  fail_if_probe apply;
  let expr =
    Simplify_common.split_direct_over_application apply ~callee's_code_id
      ~callee's_code_metadata
  in
  let down_to_up dacc expr =
    let expr =
      match original_call with
      | Direct _ -> expr
      | Indirect_known_arity _ | Indirect_unknown_arity ->
        SE.notify_removed ~operation:Removed_operations.direct_call_of_indirect
          expr
    in
    down_to_up dacc expr
  in
  let dacc = charge_direct_call_of_indirect dacc ~original_call in
  simplify_expr dacc expr ~down_to_up

let replace_apply_by_invalid dacc ~down_to_up reason =
  down_to_up dacc (SE.simplified_invalid reason)

let arity_mismatch ~(params_arity : [`Complex] Flambda_arity.t)
    ~(args_arity : [`Complex] Flambda_arity.t) =
  (* This checks the shortest of the two arities against the prefix of the same
     size of the other. *)
  let rec has_mismatch params args =
    match params, args with
    | [], _ | _, [] -> false
    | param :: params, arg :: args ->
      let c = List.compare_lengths param arg in
      if c = 0
      then
        List.exists2
          (fun param_component arg_component ->
            not (K.equal (KS.kind param_component) (KS.kind arg_component)))
          param arg
        || has_mismatch params args
      else true
  in
  let params = Flambda_arity.unarize_per_parameter params_arity in
  let args = Flambda_arity.unarize_per_parameter args_arity in
  has_mismatch params args

let simplify_function_call_where_callee's_type_unavailable dacc apply
    (call : Call_kind.Function_call.t) ~down_to_up =
  fail_if_probe apply;
  let denv = DA.denv dacc in
  if Are_rebuilding_terms.do_rebuild_terms (DE.are_rebuilding_terms denv)
  then
    Inlining_report.record_decision_at_call_site_for_unknown_function
      ~pass:Inlining_report.Pass.Before_simplify
      ~tracker:(DE.inlining_history_tracker denv)
      ~apply ();
  let env_at_use = denv in
  let dacc, use_id =
    match Apply.continuation apply with
    | Never_returns -> dacc, None
    | Return continuation ->
      let dacc, use_id =
        DA.record_continuation_use dacc continuation
          (Non_inlinable { escaping = true })
          ~env_at_use
          ~arg_types:
            (T.unknown_types_from_arity (Apply.return_arity apply)
               ~alloc_mode:
                 (Apply.return_mode apply |> Alloc_mode.For_applications.as_type)
               ~machine_width:(DE.machine_width denv))
      in
      dacc, Some use_id
  in
  let dacc, exn_cont_use_id =
    DA.record_continuation_use dacc
      (Exn_continuation.exn_handler (Apply.exn_continuation apply))
      (Non_inlinable { escaping = true })
      ~env_at_use:(DA.denv dacc)
      ~arg_types:
        (T.unknown_types_from_arity
           (Exn_continuation.arity (Apply.exn_continuation apply))
           ~machine_width:(DE.machine_width (DA.denv dacc)))
  in
  let call_kind =
    match call with
    | Indirect_unknown_arity -> Call_kind.indirect_function_call_unknown_arity
    | Indirect_known_arity Unknown ->
      Call_kind.indirect_function_call_known_arity ~code_ids:Unknown
    | Indirect_known_arity (Known code_ids) ->
      (* If this records a non-simplified code id, we can't continue keeping
         track of the possible code ids without maintaining this non-simplified
         code id alive, so we just forget everything. *)
      if Code_id.Set.disjoint code_ids (DA.code_ids_never_simplified dacc)
      then
        Call_kind.indirect_function_call_known_arity ~code_ids:(Known code_ids)
      else Call_kind.indirect_function_call_known_arity ~code_ids:Unknown
    | Direct code_id ->
      (* Keep the code ID if it corresponds to a simplified function, otherwise
         demote it to avoid keeping non-simplified code alive. Keep the
         function's arity as it is never allowed to change. *)
      if Code_id.Set.mem code_id (DA.code_ids_never_simplified dacc)
      then Call_kind.indirect_function_call_known_arity ~code_ids:Unknown
      else Call_kind.direct_function_call code_id
  in
  let apply = Apply_expr.with_call_kind apply call_kind in
  let apply =
    Apply_expr.with_inlined_attribute apply
      (Inlined_attribute.with_use_info (Apply.inlined apply)
         Unused_because_function_unknown)
  in
  let dacc =
    record_free_names_of_apply_as_used ~use_id ~exn_cont_use_id dacc apply
  in
  down_to_up dacc
    (SE.simplified_apply apply ~use_id ~exn_cont_use_id ~is_cold:false)

let simplify_direct_function_call ~simplify_expr ~rebuild_expr dacc apply
    ~callee's_code_id_from_type ~callee's_code_metadata_from_type
    ~callee's_code_ids_from_call_kind ~callee's_function_slot ~original_call
    ~result_arity ~result_types ~recursive ~must_be_detupled
    ~closure_alloc_mode_from_type function_decl ~down_to_up ~call
    ~inlined_forwarded_from =
  let result_types : _ Or_unknown_or_bottom.t =
    match Apply.probe apply, Apply.inlined apply with
    | None, _ -> result_types
    | Some _, Never_inlined ->
      (* The handler of a disabled probe is not called, so nothing can be
         deduced from its result types (in particular, the probe may return even
         if the handler never does). *)
      Unknown
    | ( Some _,
        ( Hint_inlined | Forward_inlined | Unroll _ | Default_inlined
        | Always_inlined _ ) ) ->
      Misc.fatal_errorf
        "[Apply] terms with a [probe] (i.e. that call a tracing probe) must \
         always be marked as [Never_inline]:@ %a"
        Apply.print apply
  in
  let callee's_code_ids : _ Or_bottom.t =
    match (callee's_code_ids_from_call_kind : _ Or_unknown.t) with
    | Unknown -> Ok (Code_id.Set.singleton callee's_code_id_from_type)
    | Known callee's_code_ids_from_call_kind ->
      let typing_env = DA.typing_env dacc in
      Code_age_relation.meet_set
        (TE.code_age_relation typing_env)
        ~resolver:(TE.code_age_relation_resolver typing_env)
        callee's_code_ids_from_call_kind
        (Code_id.Set.singleton callee's_code_id_from_type)
  in
  match callee's_code_ids with
  | Bottom ->
    replace_apply_by_invalid dacc ~down_to_up (Closure_type_was_invalid apply)
  | Ok callee's_code_ids ->
    let callee's_code_id, callee's_code_metadata =
      (* XXX: go to indirect_known_arity if there are multiple code ids even
         with the types.

         bclement: We need to be careful not to prevent inlining by doing
         this. *)
      match Code_id.Set.get_singleton callee's_code_ids with
      | None -> callee's_code_id_from_type, callee's_code_metadata_from_type
      | Some callee's_code_id -> (
        match DE.find_code_metadata_exn (DA.denv dacc) callee's_code_id with
        | exception Not_found ->
          (* This can happen if we have a more precise code id from the call
             kind, but we don't have the metadata for it. This should be rare
             (and will trigger warning 58 when we try to load the metadata for
             this code id); in that case, we use the metadata that we do have
             available for the code id from the type. *)
          callee's_code_id_from_type, callee's_code_metadata_from_type
        | callee's_code_metadata -> callee's_code_id, callee's_code_metadata)
    in
    let call_kind = Call_kind.direct_function_call callee's_code_id in
    let apply = Apply.with_call_kind apply call_kind in
    let params_arity = Code_metadata.params_arity callee's_code_metadata in
    (* A function declaration with [is_tupled = true] must be treated specially:

       - Direct calls adopt the normal calling convention of the code's body,
       i.e. that given by [Code.params_arity].

       - Indirect calls adopt the calling convention consisting of a single
       tuple argument, irrespective of what [Code.params_arity] says. *)
    let args_arity = Apply.args_arity apply in
    if must_be_detupled
    then
      simplify_direct_tuple_application ~simplify_expr dacc apply
        ~callee's_code_id ~callee's_code_metadata ~down_to_up
    else if arity_mismatch ~params_arity ~args_arity
    then
      if Flambda_features.kind_checks ()
      then
        Misc.fatal_errorf
          "Mismatched arities for arguments to direct OCaml function call@ \
           (expected %a, found %a):@ %a"
          Flambda_arity.print params_arity Flambda_arity.print args_arity
          Apply.print apply
      else
        replace_apply_by_invalid dacc ~down_to_up
          (Direct_application_parameter_kind_mismatch
             { params_arity; args_arity; apply })
    else
      let args_arity = Apply.args_arity apply in
      let provided_num_args = Flambda_arity.num_params args_arity in
      let num_params = Flambda_arity.num_params params_arity in
      let result_arity_of_application = Apply.return_arity apply in
      if provided_num_args = num_params
      then
        if
          (* This check can only be performed for exact applications:

             - In the partial application case, the type checker should have
             specified kind Value as the return kind of the application
             (propagated through Lambda to this point), and it would be wrong to
             compare against the return arity of the fully-applied function.

             - In the overapplication case, the correct return arity is only
             present on the application expression, so all we can do is check
             that the function being overapplied returns kind Value. *)
          not
            (Flambda_arity.equal_ignoring_subkinds result_arity
               result_arity_of_application)
        then
          if Flambda_features.kind_checks ()
          then
            Misc.fatal_errorf
              "Wrong return arity for direct OCaml function call@ (expected \
               %a, found %a):@ %a"
              Flambda_arity.print result_arity Flambda_arity.print
              result_arity_of_application Apply.print apply
          else
            replace_apply_by_invalid dacc ~down_to_up
              (Application_result_kind_mismatch (result_arity, apply))
        else
          simplify_direct_full_application ~simplify_expr ~rebuild_expr dacc
            apply (Some function_decl) ~params_arity ~result_arity ~result_types
            ~down_to_up ~original_call ~callee's_code_metadata
            ~inlined_forwarded_from
      else if provided_num_args > num_params
      then
        if
          (* See comment above. *)
          not (Flambda_arity.is_one_param_of_kind_value result_arity)
        then
          if Flambda_features.kind_checks ()
          then
            Misc.fatal_errorf
              "Non-singleton-value return arity for overapplied OCaml \
               function:@ %a"
              Apply.print apply
          else
            replace_apply_by_invalid dacc ~down_to_up
              (Application_result_kind_mismatch (result_arity, apply))
        else
          simplify_direct_over_application ~simplify_expr dacc apply ~down_to_up
            ~original_call ~callee's_code_id ~callee's_code_metadata
      else if provided_num_args > 0 && provided_num_args < num_params
      then
        if
          (* See comment above. *)
          not
            (Flambda_arity.is_one_param_of_kind_value
               result_arity_of_application)
        then
          if Flambda_features.kind_checks ()
          then
            Misc.fatal_errorf
              "Non-singleton-value return arity for partially-applied OCaml \
               function:@ %a"
              Apply.print apply
          else
            replace_apply_by_invalid dacc ~down_to_up
              (Application_result_kind_mismatch
                 ( Flambda_arity.create_singletons
                     [Flambda_kind.With_subkind.any_value],
                   apply ))
        else if DE.disable_partial_application_stub_generation (DA.denv dacc)
        then
          simplify_function_call_where_callee's_type_unavailable dacc apply
            (call : Call_kind.Function_call.t)
            ~down_to_up
        else
          simplify_direct_partial_application ~simplify_expr dacc apply
            ~callee's_code_id ~callee's_code_metadata ~callee's_function_slot
            ~param_arity:params_arity
            ~param_modes:(Code_metadata.param_modes callee's_code_metadata)
            ~args_arity ~result_arity ~recursive ~down_to_up ~original_call
            ~closure_alloc_mode_from_type
            ~first_complex_local_param:
              (Code_metadata.first_complex_local_param callee's_code_metadata)
      else
        Misc.fatal_errorf
          "Function with %d params when simplifying direct OCaml function call \
           with %d arguments: %a"
          num_params provided_num_args Apply.print apply

let simplify_function_call ~simplify_expr ~rebuild_expr dacc apply ~callee_ty
    (call : Call_kind.Function_call.t) ~down_to_up ~inlined_forwarded_from =
  (* Function declarations and params and body might not have the same calling
     convention. Currently the only case when it happens is for tupled
     functions. For such functions, the function_declaration declares a
     param_arity with a single argument (which is the tuple), whereas the code
     body takes an argument for each field of the tuple (the body is currified).

     When simplifying a function call, it can happen that we need to change the
     calling convention. Currently this only happens when we have a generic call
     (Indirect_unknown_arity), which uses the generic/function_declaration
     calling convention, but we simplify it into a direct call, which uses the
     callee's code calling convention. In this case, we need to "detuple" the
     call in order to correctly adapt to the change in calling convention. *)
  let call_must_be_detupled is_function_decl_tupled =
    match call with
    | Direct _ | Indirect_known_arity _ ->
      (* In these cases, the calling convention already used in the application
         being simplified is that of the code actually called. Thus we must not
         detuple the function. *)
      false
    | Indirect_unknown_arity ->
      (* In the indirect case, the calling convention used currently is the
         generic one. Thus we need to detuple the call iff the function
         declaration is tupled. *)
      is_function_decl_tupled
  in
  let type_unavailable call =
    simplify_function_call_where_callee's_type_unavailable dacc apply call
      ~down_to_up
  in
  let not_a_closure () =
    down_to_up dacc (SE.simplified_invalid (Closure_type_was_invalid apply))
  in
  (* CR-someday mshinwell: Should this be using [meet_shape], like for
     primitives? *)
  let denv = DA.denv dacc in
  match callee_ty with
  | None -> (
    match call with
    | Direct callee's_code_id -> (
      match DE.find_code_metadata_exn denv callee's_code_id with
      | exception Not_found -> type_unavailable call
      | callee's_code_metadata ->
        simplify_direct_full_application ~simplify_expr ~rebuild_expr dacc apply
          None
          ~params_arity:(Code_metadata.params_arity callee's_code_metadata)
          ~result_arity:(Code_metadata.result_arity callee's_code_metadata)
          ~result_types:(Code_metadata.result_types callee's_code_metadata)
          ~down_to_up ~original_call:call ~callee's_code_metadata
          ~inlined_forwarded_from)
    | Indirect_known_arity _ | Indirect_unknown_arity ->
      Misc.fatal_errorf
        "No callee provided for non-direct OCaml function call:@ %a" Apply.print
        apply)
  | Some callee_ty -> (
    match T.meet_single_closures_entry (DE.typing_env denv) callee_ty with
    | Known_result
        ( callee's_function_slot,
          closure_alloc_mode_from_type,
          _closures_entry,
          func_decl_type ) -> (
      let callee's_code_ids_from_call_kind : _ Or_unknown.t =
        match call with
        | Direct code_id -> Known (Code_id.Set.singleton code_id)
        | Indirect_known_arity code_ids -> code_ids
        | Indirect_unknown_arity -> Unknown
      in
      let callee's_code_id_from_type = T.Function_type.code_id func_decl_type in
      match DE.find_code_metadata_exn denv callee's_code_id_from_type with
      | exception Not_found -> type_unavailable call
      | callee's_code_metadata_from_type ->
        let must_be_detupled =
          call_must_be_detupled
            (Code_metadata.is_tupled callee's_code_metadata_from_type)
        in
        simplify_direct_function_call ~simplify_expr ~rebuild_expr dacc apply
          ~callee's_code_id_from_type ~callee's_code_metadata_from_type
          ~callee's_code_ids_from_call_kind ~callee's_function_slot
          ~original_call:call
          ~result_arity:
            (Code_metadata.result_arity callee's_code_metadata_from_type)
          ~result_types:
            (Code_metadata.result_types callee's_code_metadata_from_type)
          ~recursive:(Code_metadata.recursive callee's_code_metadata_from_type)
          ~must_be_detupled ~closure_alloc_mode_from_type func_decl_type
          ~down_to_up ~call ~inlined_forwarded_from)
    | Need_meet -> (
      match call with
      | Direct _ | Indirect_known_arity _ -> type_unavailable call
      | Indirect_unknown_arity -> (
        (* If the call is to a known set of potential code IDs that all have the
           same arity as the actual arguments of the call, promote it to an
           [Indirect_known_arity] call, skipping [caml_applyN]. *)
        match T.meet_code_ids (DE.typing_env denv) callee_ty with
        | Known_result code_ids ->
          let args_arity = Apply.args_arity apply in
          if
            Code_id.Set.for_all
              (fun code_id ->
                match DE.find_code_metadata_exn denv code_id with
                | exception Not_found -> false
                | code_metadata ->
                  let params_arity = Code_metadata.params_arity code_metadata in
                  let is_tupled = Code_metadata.is_tupled code_metadata in
                  (not is_tupled)
                  && Flambda_arity.equal_ignoring_subkinds args_arity
                       params_arity)
              code_ids
          then
            type_unavailable
              (Call_kind.Function_call.indirect_known_arity
                 ~code_ids:(Known code_ids))
          else type_unavailable call
        | Need_meet -> type_unavailable call
        | Invalid -> not_a_closure ()))
    | Invalid -> not_a_closure ())

type ('a, 'b) simplify_apply_shared_result =
  | Ok of 'a
  | Invalid of 'b

let simplify_apply_shared dacc apply : _ simplify_apply_shared_result =
  let callee_ty, simplified_callee =
    match Apply.callee apply with
    | None -> None, None
    | Some callee ->
      let callee_ty, simplified_callee =
        S.simplify_simple dacc callee ~min_name_mode:NM.normal
      in
      Some callee_ty, Some simplified_callee
  in
  let { S.simples = args; simple_tys = arg_types } =
    S.simplify_simples dacc (Apply.args apply)
  in
  let kind_mismatch = ref false in
  List.iter2
    (fun kind_with_subkind arg_type ->
      let kind = K.With_subkind.kind kind_with_subkind in
      if not (K.equal kind (T.kind arg_type))
      then
        if not (Flambda_features.kind_checks ())
        then kind_mismatch := true
        else
          Misc.fatal_errorf
            "Argument kind %a from arity does not match kind from type %a for \
             application:@ %a"
            K.print kind T.print arg_type Apply.print apply)
    (Flambda_arity.unarize (Apply.args_arity apply))
    arg_types;
  if !kind_mismatch
  then
    Invalid
      (List.map T.kind arg_types
      |> List.map K.With_subkind.anything
      |> Flambda_arity.create_singletons)
  else
    let inlining_state =
      Inlining_state.combine
        ~from_env:(DE.get_inlining_state (DA.denv dacc))
        ~from_metadata:(Apply.inlining_state apply)
    in
    let inlined, inlined_forwarded_from =
      match Apply.inlined apply with
      | ( Never_inlined | Default_inlined | Unroll _ | Always_inlined _
        | Hint_inlined ) as inlined ->
        inlined, None
      | Forward_inlined as inlined -> (
        match DE.inlined_attribute_to_forward (DA.denv dacc) with
        | None -> inlined, None
        | Some (inlined_from_env, ~forwarded_from) ->
          inlined_from_env, Some forwarded_from)
    in
    let apply =
      Apply.create ~callee:simplified_callee
        ~continuation:(Apply.continuation apply)
        (Apply.exn_continuation apply)
        ~args ~args_arity:(Apply.args_arity apply)
        ~return_arity:(Apply.return_arity apply)
        ~call_kind:(Apply.call_kind apply)
        ~return_mode:(Apply.return_mode apply)
        (DE.add_inlined_debuginfo (DA.denv dacc) (Apply.dbg apply))
        ~callsite_counter:(Apply.callsite_counter apply)
        ~inlined ~inlining_state ~probe:(Apply.probe apply)
        ~position:(Apply.position apply) ~yielding:(Apply.yielding apply)
        ~relative_history:
          (Inlining_history.Relative.concat
             ~earlier:(DE.relative_history (DA.denv dacc))
             ~later:(Apply.relative_history apply))
    in
    Ok (dacc, callee_ty, apply, arg_types, inlined_forwarded_from)

let simplify_method_call dacc apply ~callee_ty ~kind:_ ~obj ~down_to_up =
  fail_if_probe apply;
  let callee_kind = T.kind callee_ty in
  if not (K.is_value callee_kind)
  then
    Misc.fatal_errorf "Method call with callee of wrong kind %a: %a" K.print
      callee_kind T.print callee_ty;
  let apply_cont =
    match Apply.continuation apply with
    | Never_returns ->
      Misc.fatal_error "Cannot simplify a method call that never returns"
    | Return continuation -> continuation
  in
  let denv = DA.denv dacc in
  DE.check_simple_is_bound denv obj;
  let dacc, use_id =
    DA.record_continuation_use dacc apply_cont
      (Non_inlinable { escaping = true })
      ~env_at_use:denv
      ~arg_types:
        (T.unknown_types_from_arity (Apply.return_arity apply)
           ~alloc_mode:
             (Apply.return_mode apply |> Alloc_mode.For_applications.as_type)
           ~machine_width:(DE.machine_width denv))
  in
  let dacc, exn_cont_use_id =
    DA.record_continuation_use dacc
      (Exn_continuation.exn_handler (Apply.exn_continuation apply))
      (Non_inlinable { escaping = true })
      ~env_at_use:(DA.denv dacc)
      ~arg_types:
        (T.unknown_types_from_arity
           (Exn_continuation.arity (Apply.exn_continuation apply))
           ~machine_width:(DE.machine_width (DA.denv dacc)))
  in
  let dacc =
    record_free_names_of_apply_as_used dacc ~use_id:(Some use_id)
      ~exn_cont_use_id apply
  in
  down_to_up dacc
    (SE.simplified_apply apply ~use_id:(Some use_id) ~exn_cont_use_id
       ~is_cold:false)

let simplify_c_call ~simplify_expr dacc apply ~callee_ty ~arg_types ~down_to_up
    =
  fail_if_probe apply;
  let return_arity = Apply.return_arity apply in
  let callee_kind = T.kind callee_ty in
  if not (K.is_value callee_kind)
  then
    Misc.fatal_errorf "C callees must be of kind [Value], not %a: %a" K.print
      callee_kind T.print callee_ty;
  let simplified =
    Simplify_extcall.simplify_extcall dacc apply ~callee_ty ~arg_types
  in
  match simplified with
  | Specialised (dacc, expr, operation) ->
    let dacc = charge_removed_operation dacc operation in
    let down_to_up dacc expr =
      down_to_up dacc (SE.notify_removed ~operation expr)
    in
    simplify_expr dacc expr ~down_to_up
  | Unchanged { return_types } ->
    let dacc, use_id =
      match Apply.continuation apply with
      | Return apply_continuation ->
        let apply_continuation_arg_types =
          let from_arity =
            T.unknown_types_from_arity return_arity
              ~alloc_mode:
                (Apply.return_mode apply |> Alloc_mode.For_applications.as_type)
              ~machine_width:(DE.machine_width (DA.denv dacc))
          in
          match return_types with
          | Unknown -> from_arity
          | Known return_types ->
            assert (List.compare_lengths return_types from_arity = 0);
            return_types
        in
        let dacc, use_id =
          DA.record_continuation_use dacc apply_continuation
            (Non_inlinable { escaping = true })
            ~env_at_use:(DA.denv dacc) ~arg_types:apply_continuation_arg_types
        in
        dacc, Some use_id
      | Never_returns -> dacc, None
    in
    let dacc, exn_cont_use_id =
      DA.record_continuation_use dacc
        (Exn_continuation.exn_handler (Apply.exn_continuation apply))
        (Non_inlinable { escaping = true })
        ~env_at_use:(DA.denv dacc)
        ~arg_types:
          (T.unknown_types_from_arity
             (Exn_continuation.arity (Apply.exn_continuation apply))
             ~machine_width:(DE.machine_width (DA.denv dacc)))
    in
    let dacc =
      record_free_names_of_apply_as_used dacc ~use_id ~exn_cont_use_id apply
    in
    down_to_up dacc
      (SE.simplified_apply apply ~use_id ~exn_cont_use_id ~is_cold:false)
  | Invalid ->
    replace_apply_by_invalid dacc ~down_to_up (Closure_type_was_invalid apply)

let simplify_effect_op dacc apply (op : Call_kind.Effect.t) ~down_to_up =
  fail_if_probe apply;
  let denv = DA.denv dacc in
  let op =
    let module E = Call_kind.Effect in
    let[@inline] simplify_simple simple =
      let _ty, simple =
        S.simplify_simple dacc simple ~min_name_mode:NM.normal
      in
      simple
    in
    match op with
    | Perform { eff } -> E.perform ~eff:(simplify_simple eff)
    | Reperform { eff; cont; last_fiber } ->
      E.reperform ~eff:(simplify_simple eff) ~cont:(simplify_simple cont)
        ~last_fiber:(simplify_simple last_fiber)
    | With_stack { valuec; exnc; effc; f; arg } ->
      E.with_stack ~valuec:(simplify_simple valuec) ~exnc:(simplify_simple exnc)
        ~effc:(simplify_simple effc) ~f:(simplify_simple f)
        ~arg:(simplify_simple arg)
    | With_stack_preemptible { valuec; exnc; effc; handle_tick; f; arg } ->
      E.with_stack_preemptible ~valuec:(simplify_simple valuec)
        ~exnc:(simplify_simple exnc) ~effc:(simplify_simple effc)
        ~handle_tick:(simplify_simple handle_tick)
        ~f:(simplify_simple f) ~arg:(simplify_simple arg)
    | Continue { cont; value } ->
      E.continue ~cont:(simplify_simple cont) ~value:(simplify_simple value)
    | Discontinue { cont; exn } ->
      E.discontinue ~cont:(simplify_simple cont) ~exn:(simplify_simple exn)
    | Discontinue_with_backtrace { cont; exn; bt } ->
      E.discontinue_with_backtrace ~cont:(simplify_simple cont)
        ~exn:(simplify_simple exn) ~bt:(simplify_simple bt)
  in
  let apply = Apply.with_call_kind apply (Call_kind.effect_ op) in
  let dacc, use_id =
    match Apply.continuation apply with
    | Never_returns -> dacc, None
    | Return continuation ->
      let dacc, use_id =
        DA.record_continuation_use dacc continuation
          (Non_inlinable { escaping = true })
          ~env_at_use:denv
          ~arg_types:
            (T.unknown_types_from_arity (Apply.return_arity apply)
               ~alloc_mode:
                 (Apply.return_mode apply |> Alloc_mode.For_applications.as_type)
               ~machine_width:(DE.machine_width denv))
      in
      dacc, Some use_id
  in
  let dacc, exn_cont_use_id =
    DA.record_continuation_use dacc
      (Exn_continuation.exn_handler (Apply.exn_continuation apply))
      (Non_inlinable { escaping = true })
      ~env_at_use:(DA.denv dacc)
      ~arg_types:
        (T.unknown_types_from_arity
           (Exn_continuation.arity (Apply.exn_continuation apply))
           ~machine_width:(DE.machine_width (DA.denv dacc)))
  in
  let dacc =
    record_free_names_of_apply_as_used dacc ~use_id ~exn_cont_use_id apply
  in
  down_to_up dacc
    (SE.simplified_apply apply ~use_id ~exn_cont_use_id ~is_cold:false)

let simplify_apply ~simplify_expr ~rebuild_expr dacc apply ~down_to_up =
  match simplify_apply_shared dacc apply with
  | Invalid args_arity ->
    replace_apply_by_invalid dacc ~down_to_up
      (Application_argument_kind_mismatch (args_arity, apply))
  | Ok (dacc, callee_ty, apply, arg_types, inlined_forwarded_from) -> (
    match Apply.call_kind apply with
    | Function { function_call } ->
      simplify_function_call ~simplify_expr ~rebuild_expr dacc apply ~callee_ty
        function_call ~down_to_up ~inlined_forwarded_from
    | Method { kind; obj } ->
      let callee_ty =
        match callee_ty with
        | Some callee_ty -> callee_ty
        | None ->
          Misc.fatal_errorf "No callee provided for method call:@ %a"
            Apply.print apply
      in
      simplify_method_call dacc apply ~callee_ty ~kind ~obj ~down_to_up
    | C_call
        { needs_caml_c_call = _;
          is_c_builtin = _;
          effects = _;
          coeffects = _;
          fat_ptr_arg_starts = _
        } ->
      let callee_ty =
        match callee_ty with
        | Some callee_ty -> callee_ty
        | None ->
          Misc.fatal_errorf "No callee provided for C call:@ %a" Apply.print
            apply
      in
      simplify_c_call ~simplify_expr dacc apply ~callee_ty ~arg_types
        ~down_to_up
    | Effect op -> simplify_effect_op dacc apply op ~down_to_up)
