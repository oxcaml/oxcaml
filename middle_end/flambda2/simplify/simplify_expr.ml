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

open! Simplify_import

let rebuild_terminator (terminator : Simplified_expr.simplified_terminator) uacc
    ~after_rebuild =
  match terminator with
  | Simplified_apply simplified_apply ->
    Simplify_apply_expr.rebuild_apply simplified_apply uacc ~after_rebuild
  | Simplified_apply_cont { apply_cont; args; rewrite_id } ->
    Simplify_apply_cont_expr.rebuild_apply_cont apply_cont ~args ~rewrite_id
      uacc ~after_rebuild
  | Simplified_switch simplified_switch ->
    Simplify_switch_expr.rebuild_switch simplified_switch uacc ~after_rebuild
  | Simplified_invalid invalid -> EB.rebuild_invalid uacc invalid ~after_rebuild

let simplified_expr_header dacc =
  match DE.closure_info (DA.denv dacc) with
  | Not_in_a_closure -> "During Simplify (toplevel)"
  | In_a_set_of_closures_but_not_yet_in_a_specific_closure ->
    "During Simplify (??)"
  | Closure
      { code_id;
        return_continuation = _;
        exn_continuation = _;
        my_closure = _;
        my_alloc_region = _;
        loopify_state = _
      } ->
    Format.asprintf "During Simplify of %a" Code_id.print code_id

let print_simplified_expr ppf (lifted_constants_before, expr, dacc) =
  let lifted_constants =
    LCS.diff ~ancestor:lifted_constants_before (DA.get_lifted_constants dacc)
  in
  Format.fprintf ppf "%a@\n%a" LCS.print lifted_constants Simplified_expr.print
    expr

let rec rebuild_expr0 (expr : Simplified_expr.t) uacc ~after_rebuild =
  let { Simplified_expr.simplified_lets_and_let_conts;
        simplified_terminator;
        removed_operations;
        is_cold
      } =
    expr
  in
  let rec rebuild_lets_and_let_conts simplified_lets_and_let_conts uacc
      ~after_rebuild =
    match
      (simplified_lets_and_let_conts : SE.simplified_lets_and_let_conts)
    with
    | Simplified_terminator ->
      rebuild_terminator simplified_terminator uacc
        ~after_rebuild:(fun expr uacc ->
          let expr = if is_cold then RE.mark_as_cold expr else expr in
          let expr = RE.notify_removed ~operation:removed_operations expr in
          after_rebuild expr uacc)
    | Simplified_let (simplified_let, simplified_lets_and_let_conts) ->
      rebuild_lets_and_let_conts simplified_lets_and_let_conts uacc
        ~after_rebuild:(fun body uacc ->
          Simplify_let_expr.rebuild_let (simplified_let, body) uacc
            ~after_rebuild)
    | Simplified_let_cont (let_cont, simplified_lets_and_let_conts) ->
      Simplify_let_cont_expr.rebuild_let_cont
        ~rebuild_body:rebuild_lets_and_let_conts ~rebuild_expr:rebuild_expr0
        (let_cont, simplified_lets_and_let_conts)
        uacc ~after_rebuild
    | Lifted_let_cont ({ denv = _; handlers }, _) ->
      Misc.fatal_errorf "Cannot rebuild a let cont which was lifted:@ %a"
        Original_handlers.print handlers
  in
  rebuild_lets_and_let_conts simplified_lets_and_let_conts uacc ~after_rebuild

let rebuild_expr expr uacc ~after_rebuild =
  Profile.record_call ~accumulate:true "rebuild" (fun () ->
      rebuild_expr0 expr uacc ~after_rebuild)

let simplify_toplevel_common dacc simplify ~params ~implicit_params
    ~return_continuation ~return_arity ~exn_continuation =
  (* The usage analysis needs a continuation whose handler holds the toplevel
     code of the function. Since such a continuation does not exist, we create a
     dummy one here. *)
  let dummy_toplevel_cont =
    Continuation.create ~name:"dummy_toplevel_continuation" ()
  in
  let dacc =
    DA.with_are_lifting_conts dacc (Are_lifting_conts.no_lifting At_toplevel)
    |> DA.with_flow_acc
         (Flow.Acc.init_toplevel ~dummy_toplevel_cont
            (Bound_parameters.append params implicit_params))
  in
  let dacc =
    DA.record_continuation dacc return_continuation
      (Flambda_arity.unarize_t return_arity)
  in
  let dacc =
    DA.record_continuation dacc exn_continuation
      (Flambda_arity.create [Singleton K.With_subkind.any_value])
  in
  let lifted_constants_before_simplify = DA.get_lifted_constants dacc in
  let expr, dacc = simplify dacc ~down_to_up:(fun dacc expr -> expr, dacc) in
  Flambda_dump.if_enabled
    ~header:(simplified_expr_header dacc)
    (DE.ppf_dump (DA.denv dacc))
    (Flambda_features.dump_simplified ())
    ~f:print_simplified_expr
    (lifted_constants_before_simplify, expr, dacc);
  let expr, uacc =
    let dacc =
      DA.map_flow_acc dacc ~f:(Flow.Acc.exit_continuation dummy_toplevel_cont)
    in
    let data_flow = DA.flow_acc dacc in
    let closure_info = DE.closure_info (DA.denv dacc) in
    (* The code_age_relation and used value_slots are only correct at toplevel,
       and they are only necessary to compute the live code ids, which are only
       used when simplifying at the toplevel. So if we are in a closure, we use
       empty/dummy values for the code_age_relation and used_value_slots, and in
       return we do not use the reachable_code_id part of the data_flow
       analysis. *)
    let code_age_relation, used_value_slots, print_name =
      match closure_info with
      | Closure { code_id; _ } ->
        Code_age_relation.empty, Or_unknown.Unknown, Code_id.name code_id
      | In_a_set_of_closures_but_not_yet_in_a_specific_closure -> assert false
      | Not_in_a_closure ->
        ( TA.code_age_relation (DA.typing_acc dacc),
          Or_unknown.Known (DA.used_value_slots dacc),
          "toplevel" )
    in
    let flow_result =
      Flow.Analysis.analyze data_flow ~print_name ~code_age_relation
        ~used_value_slots
        ~code_ids_to_never_delete:(DA.code_ids_to_never_delete dacc)
        ~specialization_map:(DA.specialization_map dacc)
        ~return_continuation ~exn_continuation
        ~machine_width:(DE.machine_width (DA.denv dacc))
    in
    (* Propagate upwards the coldness information on the return/exn continuation
       that we collected downwards. *)
    let continuation_is_cold cont =
      match CUE.get_continuation_uses (DA.continuation_uses_env dacc) cont with
      | None -> (* never returned *) false
      | Some uses ->
        Continuation_uses.get_uses uses
        |> List.for_all (fun use ->
            One_continuation_use.env_at_use use |> DE.is_cold)
    in
    let uenv =
      UE.add_function_return_or_exn_continuation
        ~is_cold:(continuation_is_cold return_continuation)
        (UE.create
           (DA.are_rebuilding_terms dacc)
           ~machine_width:(DE.machine_width (DA.denv dacc)))
        return_continuation
        (Flambda_arity.unarize_t return_arity)
    in
    let uenv =
      UE.add_function_return_or_exn_continuation uenv exn_continuation
        ~is_cold:(continuation_is_cold exn_continuation)
        (Flambda_arity.create_singletons [K.With_subkind.any_value])
    in
    let uacc =
      UA.create ~initial_lifted_constants:LCS.empty ~flow_result
        ~compute_slot_offsets:true uenv dacc
    in
    let uacc =
      if
        Flow.Analysis.did_perform_mutable_unboxing flow_result
        || Flow.Analysis.added_useful_alias_in_loop (DA.typing_env dacc)
             data_flow flow_result
      then UA.set_resimplify uacc
      else uacc
    in
    rebuild_expr expr uacc ~after_rebuild:(fun expr uacc ->
        (* Place any remaining lifted constants, but only when at toplevel. When
           inside a closure, constants are accumulated and will be moved to the
           outer downwards accumulator. *)
        match UA.lifted_constants uacc with
        | In_a_closure _ -> expr, uacc
        | At_toplevel _ ->
          Simplify_common.place_all_remaining_lifted_constants expr uacc)
  in
  (* We don't check occurrences of variables or symbols here because the check
     required depends on whether we're dealing with a lambda or the whole
     compilation unit. Instead these checks are in [Simplify] or
     [Simplify_set_of_closures]. *)
  NO.fold_continuations_including_in_trap_actions (RE.free_names expr) ~init:()
    ~f:(fun () cont ->
      if
        (not (Continuation.equal cont return_continuation))
        && not (Continuation.equal cont exn_continuation)
      then
        Misc.fatal_errorf
          "Continuation %a should not be free in toplevel expression after \
           simplification (return continuation %a, exn continuation %a):@ %a"
          Continuation.print cont
          (RE.print (UA.are_rebuilding_terms uacc))
          expr Continuation.print return_continuation Continuation.print
          exn_continuation);
  expr, uacc

(* CR-someday mshinwell: Need to simplify each [dbg] we come across. *)
(* CR-someday mshinwell: Consider defunctionalising to remove the [k]. *)

let rec simplify_expr dacc expr ~down_to_up :
    Simplified_expr.t * Downwards_acc.t =
  match Expr.descr expr with
  | Let let_expr -> simplify_let dacc let_expr ~down_to_up
  | Let_cont let_cont ->
    Simplify_let_cont_expr.simplify_let_cont ~simplify_expr dacc let_cont
      ~down_to_up
  | Apply apply ->
    Simplify_apply_expr.simplify_apply ~simplify_expr ~rebuild_expr dacc apply
      ~down_to_up
  | Apply_cont apply_cont ->
    Simplify_apply_cont_expr.simplify_apply_cont dacc apply_cont ~down_to_up
  | Switch switch ->
    Simplify_switch_expr.simplify_switch dacc switch ~down_to_up
  | Invalid { message } ->
    (* CR mshinwell: Make sure that a program can be simplified to just
       [Invalid]. *)
    down_to_up dacc (Simplified_expr.simplified_invalid (Message message))

and simplify_function_body dacc expr ~return_continuation ~return_arity
    ~exn_continuation ~(loopify_state : Loopify_state.t) ~params
    ~implicit_params =
  let alloc_region = Simplify_common.get_my_alloc_region dacc in
  let expr = Boxed_param_reconstruction.rewrite_function ~alloc_region expr in
  match loopify_state with
  | Do_not_loopify ->
    simplify_toplevel_common dacc
      (fun dacc -> simplify_expr dacc expr)
      ~params ~implicit_params ~return_continuation ~return_arity
      ~exn_continuation
  | Loopify cont ->
    let call_self_cont_expr =
      let args = Bound_parameters.simples params in
      Expr.create_apply_cont
        (Apply_cont_expr.create cont ~args ~dbg:Debuginfo.none)
    in
    let handlers =
      Continuation.Lmap.singleton cont
        (Continuation_handler.create params ~handler:expr
           ~free_names_of_handler:Unknown ~is_exn_handler:false ~is_cold:false)
    in
    simplify_toplevel_common dacc
      (fun dacc ->
        Simplify_let_cont_expr.simplify_as_recursive_let_cont ~simplify_expr
          dacc
          (call_self_cont_expr, handlers))
      ~params ~implicit_params ~return_continuation ~return_arity
      ~exn_continuation

and[@inline always] simplify_let dacc let_expr ~down_to_up =
  Simplify_let_expr.simplify_let ~simplify_expr ~simplify_function_body dacc
    let_expr ~down_to_up

let simplify_toplevel dacc expr ~return_continuation ~return_arity
    ~exn_continuation =
  let params = Bound_parameters.empty in
  let implicit_params = Bound_parameters.empty in
  simplify_toplevel_common dacc
    (fun dacc -> simplify_expr dacc expr)
    ~params ~implicit_params ~return_continuation ~return_arity
    ~exn_continuation
