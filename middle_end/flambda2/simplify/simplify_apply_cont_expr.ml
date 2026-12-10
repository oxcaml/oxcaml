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

let inline_linearly_used_continuation uacc ~params:params' ~handler
    ~unproven_immediate_args apply_cont =
  let params = Bound_parameters.to_list params' in
  (* CR-someday mshinwell: With -g, we can end up with continuations that are
     just a sequence of phantom lets then "goto". These would normally be
     treated as aliases, but of course aren't in this scenario, unless the
     continuations are used linearly. *)
  assert (Option.is_none (AC.trap_action apply_cont));
  (* We can't easily call [simplify_expr] on the inlined body since [dacc] isn't
     the correct accumulator and environment any more. However there's no need
     to simplify the inlined body except to make use of parameter-to-argument
     bindings; we just leave them for a subsequent round of [Simplify] or
     [To_cmm] to clean up. *)
  let args = AC.args apply_cont in
  if List.compare_lengths params args <> 0
  then
    Misc.fatal_errorf
      "Parameter list@ [%a]@ does not match argument list@ [%a]@ when inlining \
       at [Apply_cont]:@ %a@ Handler to inline:@ %a"
      Bound_parameters.print params' Simple.List.print args Apply_cont.print
      apply_cont
      (RE.print (UA.are_rebuilding_terms uacc))
      handler;
  let bindings_outermost_first =
    ListLabels.map2 params args
      ~f:(fun param arg : Simplified_named.binding_to_place ->
        let param_var, param_uid = BP.var_and_uid param in
        let kind = BP.kind param in
        let refines_subkind =
          K.equal (K.With_subkind.kind kind) K.value
          && K.With_subkind.is_immediate_or_null kind
          &&
          match Simple.must_be_var arg with
          | Some (var, _) -> Variable.Set.mem var unproven_immediate_args
          | None -> false
        in
        let named =
          if refines_subkind
          then
            Named.create_prim
              (Unary (Refine_subkind kind, arg))
              (AC.debuginfo apply_cont)
          else Named.create_simple arg
        in
        (* Get rid of useless [let x = x] bindings from dataflow. *)
        if Simple.equal arg (Simple.var param_var)
        then Delete_binding { original_defining_expr = Some named }
        else
          let let_bound =
            Bound_var.create param_var param_uid Name_mode.normal
            |> Bound_pattern.singleton
          in
          let machine_width = UE.machine_width (UA.uenv uacc) in
          Keep_binding
            { let_bound;
              simplified_defining_expr =
                Simplified_named.create ~machine_width named;
              original_defining_expr = Some named
            })
  in
  let expr, _uacc =
    EB.make_new_let_bindings uacc ~bindings_outermost_first ~body:handler
  in
  expr

let rebuild_apply_cont ~args ~rewrite_id ~unproven_immediate_args apply_cont
    uacc ~after_rebuild =
  let uenv = UA.uenv uacc in
  let cont, apply_cont =
    let cont = AC.continuation apply_cont in
    match
      Continuation_callsite_map.find cont rewrite_id
        (UA.specialization_map uacc)
    with
    | exception Not_found -> cont, apply_cont
    | specialized -> specialized, AC.with_continuation apply_cont specialized
  in
  (* Get temperature information from the original apply cont before applying
     shortcuts, so that we don't lose it when following a shortcut from a cold
     to a hot continuation. *)
  let is_cold = UE.is_cold_continuation (UA.uenv uacc) cont in
  let apply_cont = AC.update_args apply_cont ~args in
  let rewrite = UE.find_apply_cont_rewrite uenv cont in
  let create_apply_cont ~apply_cont_to_expr =
    (* The function returned by this code accepts another function, which will
       be called with the [Apply_cont] expression after subjecting it to any
       rewrites (e.g. adding or removing parameters). This gives the chance of
       replacing the [Apply_cont] with something else -- in particular an
       inlined continuation -- before it is wrapped in any [Let]-expressions
       needed as a result of the rewrite. *)
    let rewrite_use_result =
      let apply_cont =
        Simplify_common.clear_demoted_trap_action_and_patch_unused_exn_bucket
          uacc apply_cont
      in
      match rewrite with
      | None -> EB.no_rewrite_apply_cont (UA.uenv uacc) apply_cont
      | Some rewrite -> EB.rewrite_apply_cont uacc rewrite rewrite_id apply_cont
    in
    let expr, uacc =
      match rewrite_use_result with
      | Invalid { message } -> RE.create_invalid (Message message), uacc
      | Apply_cont apply_cont -> apply_cont_to_expr apply_cont, uacc
      | Expr build_expr -> build_expr ~apply_cont_to_expr, uacc
    in
    after_rebuild expr uacc
  in
  let apply_cont_to_expr apply_cont =
    (* Note that we call [UE.find_continuation] on the continuation after
       resolving shortcuts, which looks like it could break linearity.

       However this is OK because we can't create shortcuts to a
       [Linearly_used_and_inlinable] continuation: shortcuts are created after
       rebuilding, at which point [Linearly_used_and_inlinable] continuations
       have already been inlined. *)
    let cont = AC.continuation apply_cont in
    match UE.find_continuation uenv cont with
    | Linearly_used_and_inlinable { params; handler } ->
      (* We must not fail to inline here, since we've already decided that the
         relevant [Let_cont] is no longer needed.

         When removing continuations don't increment the removed branch counter.
         We can't be sure that removing a continuation maps to removing a branch
         as the decision will be taken later on by the backend. If we were able
         to track the number of times each continuation is used then we would be
         able to track this a bit better (or to create a new counter to count
         the number of continuations) that became linearly used. In any case the
         impact of branches is harder to quantify than the impact of allocating
         (branches can be moved by the backend, their runtime depends on the
         branch predictor...). Underestimating the number of removed branches is
         fine. *)
      let handler = if is_cold then RE.mark_as_cold handler else handler in
      inline_linearly_used_continuation uacc ~params ~handler
        ~unproven_immediate_args apply_cont
    | Invalid { arity = _ } ->
      (* We allow this transformation even if there is a trap action, on the
         basis that there wouldn't be any opportunity to collect any backtrace,
         even if the [Apply_cont] were compiled as "raise". *)
      RE.create_invalid (Apply_cont_of_unreachable_continuation cont)
    | Non_inlinable_zero_arity _ | Non_inlinable_non_zero_arity _
    | Toplevel_or_function_return_or_exn_continuation _ ->
      (* Update temperature from the actual continuation after taking shortcuts,
         as we could have a shortcut from a hot to a cold continuation.

         CR-someday bclement: we can sometimes lose temperature information if
         we merge a [k1] (hot) -> [k2] (cold) -> [k3] (hot) shortcut chain: this
         should be replaced by a cold (rebuilt) apply_cont to [k3], but we'll
         currently create a hot one because we don't store temperature
         information in the shortcuts themselves. This seems rare enough not to
         worry about too much. *)
      let is_cold =
        is_cold
        || UE.is_cold_continuation (UA.uenv uacc)
             (Apply_cont.continuation apply_cont)
      in
      RE.create_apply_cont ~is_cold apply_cont
  in
  create_apply_cont ~apply_cont_to_expr

let simplify_apply_cont dacc apply_cont ~down_to_up =
  let { S.simples = args; simple_tys = arg_types } =
    S.simplify_simples dacc (AC.args apply_cont)
  in
  let use_kind =
    Simplify_common.apply_cont_use_kind ~context:Apply_cont_expr apply_cont
  in
  let dacc, rewrite_id =
    DA.record_continuation_use dacc
      (AC.continuation apply_cont)
      use_kind ~env_at_use:(DA.denv dacc) ~arg_types
  in
  let dacc =
    let record_args_for_data_flow data_flow =
      Flow.Acc.add_apply_cont_args
        (AC.continuation apply_cont)
        ~rewrite_id args data_flow
    in
    DA.map_flow_acc dacc ~f:record_args_for_data_flow
  in
  let dbg = AC.debuginfo apply_cont in
  let dbg = DE.add_inlined_debuginfo (DA.denv dacc) dbg in
  let apply_cont = AC.with_debuginfo apply_cont ~dbg in
  let unproven_immediate_args =
    let typing_env = DA.typing_env dacc in
    List.fold_left2
      (fun unproven arg ty ->
        match Simple.must_be_var arg with
        | Some (var, _) when K.equal (T.kind ty) K.value -> (
          match T.prove_is_a_tagged_immediate typing_env ty with
          | Proved () -> unproven
          | Unknown -> Variable.Set.add var unproven)
        | Some _ | None -> unproven)
      Variable.Set.empty args arg_types
  in
  down_to_up dacc
    (SE.simplified_apply_cont apply_cont ~args ~rewrite_id
       ~unproven_immediate_args)

let refine_immediate_args dacc apply_cont =
  let cont = AC.continuation apply_cont in
  let args = AC.args apply_cont in
  let kinds =
    Flambda_arity.unarized_components
      (Continuation_uses_env.continuation_arity
         (DA.continuation_uses_env dacc)
         cont)
  in
  if List.compare_lengths kinds args <> 0
  then None
  else
    let typing_env = DA.typing_env dacc in
    let bindings, args =
      List.fold_left2
        (fun (bindings, args) kind arg ->
          let refined =
            K.With_subkind.is_non_null_immediate kind
            && Simple.is_var arg
            &&
            let ty, _ =
              S.simplify_simple dacc arg ~min_name_mode:Name_mode.normal
            in
            match T.prove_is_a_tagged_immediate typing_env ty with
            | Proved () -> false
            | Unknown -> (
              match
                T.meet typing_env
                  (T.remove_outermost_alias typing_env ty)
                  (T.unknown_with_subkind K.With_subkind.tagged_immediate
                     ~machine_width:(DE.machine_width (DA.denv dacc)))
              with
              | Bottom -> false
              | Ok (ty, typing_env) -> (
                match T.prove_is_a_tagged_immediate typing_env ty with
                | Proved () -> true
                | Unknown -> false))
          in
          if refined
          then
            let var = Variable.create "refined" K.value in
            (var, arg) :: bindings, Simple.var var :: args
          else bindings, arg :: args)
        ([], []) kinds args
    in
    match bindings with
    | [] -> None
    | _ :: _ ->
      let dbg = AC.debuginfo apply_cont in
      let body =
        Expr.create_apply_cont (AC.update_args apply_cont ~args:(List.rev args))
      in
      Some
        (List.fold_left
           (fun body (var, arg) ->
             let bound =
               Bound_pattern.singleton
                 (Bound_var.create var Flambda_debug_uid.none Name_mode.normal)
             in
             Expr.create_let
               (Let.create bound
                  (Named.create_prim
                     (Unary (Refine_subkind K.With_subkind.tagged_immediate, arg))
                     dbg)
                  ~body ~free_names_of_body:Unknown))
           body bindings)
