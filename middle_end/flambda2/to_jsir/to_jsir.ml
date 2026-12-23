(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

open! Flambda.Import
open! Jsoo_imports.Import

let used_at_most_once ~num_occurrences_of_bound_vars fvar =
  match
    (Variable.Map.find_opt fvar num_occurrences_of_bound_vars
      : Num_occurrences.By_name_mode.t option)
  with
  | Some { normal = Zero | One; phantom = _ } -> true
  | Some { normal = More_than_one; phantom = _ } | None -> false

(** Bind a fresh variable to the result of translating [simple] into JSIR, and
    map [fvar] to this new variable in the environment. *)
let create_let_simple ~env ~res ~num_occurrences_of_bound_vars fvar simple =
  Simple.pattern_match' simple
    ~var:(fun name ~coercion:_ ->
      match To_jsir_env.delayed_tag env name with
      | Some naked
        when not (used_at_most_once ~num_occurrences_of_bound_vars fvar) ->
        let tagged, res = To_jsir_shared.tag_immediate ~res naked in
        let env = To_jsir_env.add_var env fvar tagged in
        To_jsir_env.add_naked_immediate env ~tagged ~naked, res
      | Some _ | None ->
        let env =
          To_jsir_env.add_var_alias_of_var_exn env ~var:fvar ~alias_of:name
        in
        env, res)
    ~symbol:(fun symbol ~coercion:_ ->
      To_jsir_env.add_var_alias_of_symbol_exn env ~res ~var:fvar
        ~alias_of:symbol)
    ~const:(fun const ->
      let expr = Jsir.Constant (To_jsir_shared.reg_width_const const) in
      let jvar, env, res =
        To_jsir_shared.bind_expr_to_var' ~env ~res fvar expr
      in
      To_jsir_target.set_kind jvar (Reg_width_const.kind const);
      env, res)

(** Bind a fresh variable to the result of translating [prim] into JSIR, and map
    [fvar] to this new variable in the environment. *)
let create_let_prim ~env ~res fvar prim =
  let jvar, env, res = To_jsir_primitive.primitive ~env ~res prim in
  match jvar with
  | None -> env, res
  | Some jvar ->
    Option.iter
      (To_jsir_target.set_kind_if_unset jvar)
      (To_jsir_target.jsir_kind (Flambda_primitive.result_kind' prim));
    To_jsir_env.add_var env fvar jvar, res

let delayed_tag ~env ~num_occurrences_of_bound_vars fvar
    (prim : Flambda_primitive.t) =
  match Clflags.jsir_target_exn (), prim with
  | Js, _ -> None
  | Wasm, (Nullary _ | Binary _ | Ternary _ | Quaternary _ | Variadic _) -> None
  | Wasm, Unary (op, arg) ->
    if
      Flambda_primitive.equal_unary_primitive op Tag_immediate
      && used_at_most_once ~num_occurrences_of_bound_vars fvar
    then
      Simple.pattern_match' arg
        ~var:(fun name ~coercion:_ -> Some (To_jsir_env.get_var_exn env name))
        ~symbol:(fun _ ~coercion:_ -> None)
        ~const:(fun _ -> None)
    else None

let flush_delayed_tags ~env ~res =
  List.fold_left
    (fun (env, res) (fvar, naked) ->
      let tagged, res = To_jsir_shared.tag_immediate ~res naked in
      let env = To_jsir_env.remove_delayed_tag env fvar in
      let env = To_jsir_env.add_var env fvar tagged in
      To_jsir_env.add_naked_immediate env ~tagged ~naked, res)
    (env, res)
    (To_jsir_env.delayed_tags env)

(** Apply the function pointed to by the variable in [f] with [args], bind the
    return value to a variable, and return the variable and the result. *)
let apply_fn ~res ~f ~args ~exact ~(yielding : Apply_expr.Yielding.t) =
  let yielding : Jsir.yielding_kind =
    match yielding with May_yield -> May_yield | Unyielding -> Unyielding
  in
  let apply : Jsir.expr = Apply { f; args; exact; yielding } in
  let var = Jsir.Var.fresh () in
  let res = To_jsir_result.add_call_exn res (Let (var, apply)) in
  var, res

let apply_code ~env ~res ~code_id ~closure ~args =
  let ({ code_var; arity; loc = _ } : To_jsir_result.code), res =
    To_jsir_env.get_or_declare_code_exn env ~res code_id
  in
  if List.compare_length_with args arity <> 0
  then
    Misc.fatal_errorf "Direct call of %a, of arity %d, with %d arguments"
      Code_id.print code_id arity (List.length args);
  let apply : Jsir.expr = Apply_code { code = code_var; closure; args } in
  let var = Jsir.Var.fresh () in
  let res = To_jsir_result.add_call_exn res (Let (var, apply)) in
  var, res

let closure_of_direct_call ~env ~res ~code_id ~callee =
  let code_metadata = To_jsir_env.code_metadata_exn env code_id in
  match callee with
  | _ when not (Code_metadata.is_my_closure_used code_metadata) -> None, res
  | Some callee ->
    let closure, res = To_jsir_shared.simple ~env ~res callee in
    Some closure, res
  | None ->
    Misc.fatal_errorf
      "Direct call without a callee of the code %a, which uses its closure"
      Code_id.print code_id

let apply_code_directly ~env ~res ~code_id ~callee ~args =
  let closure, res = closure_of_direct_call ~env ~res ~code_id ~callee in
  apply_code ~env ~res ~code_id ~closure ~args

let apply_callee ~env ~res ~callee ~args
    ~(function_call : Call_kind.Function_call.t) ~yielding =
  let apply_closure ~exact =
    let f, res = To_jsir_shared.simple ~env ~res callee in
    apply_fn ~res ~f ~args ~exact ~yielding
  in
  match function_call, Clflags.jsir_target_exn () with
  | Direct code_id, Wasm ->
    apply_code_directly ~env ~res ~code_id ~callee:(Some callee) ~args
  | Direct _, Js | Indirect_known_arity _, (Js | Wasm) ->
    apply_closure ~exact:true
  | Indirect_unknown_arity, (Js | Wasm) -> apply_closure ~exact:false

let apply_direct_without_callee ~env ~res ~code_id ~args ~yielding =
  match Clflags.jsir_target_exn () with
  | Js ->
    let ({ closure;
           addr = _;
           params = _;
           closure_bound_with_code = _;
           hint = _;
           loc = _
         }
          : To_jsir_env.code_id) =
      To_jsir_env.get_code_id_exn env code_id
    in
    apply_fn ~res ~f:closure ~args ~exact:true ~yielding
  | Wasm -> apply_code_directly ~env ~res ~code_id ~callee:None ~args

(** For exception continuations with multiple arguments. See comment in
    [let_cont]. *)
let assign_extra_args ~env ~res exn_handler extra_args =
  let extra_param_vars =
    if Continuation.equal (To_jsir_env.exn_continuation env) exn_handler
    then
      (* This was passed in through a parameter, so has not been declared via a
         [Let_cont] and expects zero [extra_args]. *)
      []
    else
      let ({ addr = _; exn_param = _; extra_args = extra_params_vars }
            : To_jsir_env.exn_handler) =
        To_jsir_env.get_exn_handler_exn env exn_handler
      in
      extra_params_vars
  in
  match List.length extra_param_vars <> List.length extra_args with
  | true ->
    Misc.fatal_errorf "Exception handler %a expected %d extra_args, got %d"
      Continuation.print exn_handler
      (List.length extra_param_vars)
      (List.length extra_args)
  | false ->
    List.fold_left2
      (fun res param_var arg ->
        match arg with
        | None -> res
        | Some arg ->
          To_jsir_result.add_instr_exn res
            (Set_field (param_var, 0, Non_float, arg)))
      res extra_param_vars extra_args

let rec expr ~env ~res e =
  match Expr.descr e with
  | Let e' -> let_expr ~env ~res e'
  | Let_cont e' -> let_cont ~env ~res e'
  | Apply e' -> apply_expr ~env ~res e'
  | Apply_cont e' -> apply_cont ~env ~res e'
  | Switch e' -> switch ~env ~res e'
  | Invalid { message } -> invalid ~env ~res message

and let_expr ~env ~res e =
  Let.pattern_match' e
    ~f:(fun bound_pattern ~num_occurrences_of_bound_vars ~body ->
      match Bound_pattern.name_mode bound_pattern with
      | Normal ->
        let_expr_normal ~env ~res e ~bound_pattern
          ~num_occurrences_of_bound_vars ~body
      | Phantom -> expr ~env ~res body
      | In_types ->
        Misc.fatal_errorf "Cannot bind In_types variables in terms:@ %a"
          Let.print e)

and let_expr_normal ~env ~res e ~(bound_pattern : Bound_pattern.t)
    ~num_occurrences_of_bound_vars ~body =
  let env, res =
    match bound_pattern, Let.defining_expr e with
    | Singleton v, Simple s ->
      let fvar = Bound_var.var v in
      create_let_simple ~env ~res ~num_occurrences_of_bound_vars fvar s
    | Singleton v, Prim (p, dbg) -> (
      let fvar = Bound_var.var v in
      match delayed_tag ~env ~num_occurrences_of_bound_vars fvar p with
      | Some naked -> To_jsir_env.add_delayed_tag env fvar ~naked, res
      | None ->
        To_jsir_result.with_debuginfo_exn res dbg ~event_after:true
          ~f:(fun res -> create_let_prim ~env ~res fvar p))
    | Set_of_closures bound_vars, Set_of_closures (soc, _alloc_mode) -> (
      match Clflags.jsir_target_exn () with
      | Js ->
        To_jsir_set_of_closures.dynamic_set_of_closures ~env ~res ~bound_vars
          soc
      | Wasm ->
        To_jsir_set_of_closures.dynamic_explicit_set_of_closures ~env ~res
          ~bound_vars soc)
    | Static bound_static, Static_consts consts ->
      To_jsir_static_const_group.translate ~env ~res ~translate_body:expr
        bound_static consts
    | Singleton _, Rec_info _ -> env, res
    | Singleton _, (Set_of_closures _ | Static_consts _)
    | Set_of_closures _, (Simple _ | Prim _ | Static_consts _ | Rec_info _)
    | Static _, (Simple _ | Prim _ | Set_of_closures _ | Rec_info _) ->
      Misc.fatal_errorf "Mismatch between pattern and defining expression:@ %a"
        Let.print e
  in
  expr ~env ~res body

and let_cont ~env ~res (e : Flambda.Let_cont_expr.t) =
  (* Flambda exception handlers have [extra_args], which are used to pass in
     specific instances of mutable values (that become decomposed into many
     immutable values) to the exception handler.

     Since JSIR Raise only has one argument, we use mutable variables to pass in
     the extra_args, and make sure that they are set properly before the
     Apply_cont containing the Exn_handler containing the extra_args is
     applied. *)
  let make_mutables ~res n =
    let extra_args_boxed = List.init n (fun _ -> Jsir.Var.fresh ()) in
    let res =
      List.fold_left
        (fun res var ->
          let null = Jsir.Var.fresh () in
          let res =
            To_jsir_result.add_instr_exn res (Let (null, Constant Null_))
          in
          To_jsir_result.add_instr_exn res
            (Let (var, Block (0, [| null |], Plain_block, Maybe_mutable))))
        res extra_args_boxed
    in
    extra_args_boxed, res
  in
  (* Translate the body first: it can define symbols and code IDs that dominate
     the handler. Local bindings and cached computations follow lexical scope,
     not translation order. *)
  match e with
  | Non_recursive
      { handler; num_free_occurrences = _; is_applied_with_traps = _ } ->
    Non_recursive_let_cont_handler.pattern_match handler ~f:(fun k ~body ->
        let handler = Non_recursive_let_cont_handler.handler handler in
        Continuation_handler.pattern_match handler
          ~f:(fun params ~handler:cont_body ->
            let params, handler_env =
              To_jsir_shared.bound_parameters ~env params
            in
            let res, addr = To_jsir_result.reserve_address res in
            let body_env, res =
              match Continuation_handler.is_exn_handler handler with
              | false ->
                let env = To_jsir_env.add_continuation env k addr in
                let env, res = expr ~env ~res body in
                let res =
                  To_jsir_result.new_block_with_addr_exn res ~params ~addr
                in
                env, res
              | true ->
                let exn_param, extra_args =
                  match params with
                  | [] ->
                    Misc.fatal_errorf
                      "No parameters given for exception continuation %a"
                      Continuation.print k
                  | hd :: tl -> hd, tl
                in
                let extra_args_boxed, res =
                  make_mutables ~res (List.length extra_args)
                in
                let env =
                  To_jsir_env.add_exn_handler env k ~addr ~exn_param
                    ~extra_args:extra_args_boxed
                in
                let env, res = expr ~env ~res body in
                let res =
                  To_jsir_result.new_block_with_addr_exn res ~params:[] ~addr
                in
                let res =
                  List.fold_left2
                    (fun res boxed actual ->
                      To_jsir_result.add_instr_exn res
                        (Let (actual, Field (boxed, 0, Non_float))))
                    res extra_args_boxed extra_args
                in
                env, res
            in
            let env =
              To_jsir_env.with_static_definitions handler_env ~from:body_env
            in
            expr ~env ~res cont_body))
  | Recursive handlers ->
    Recursive_let_cont_handlers.pattern_match handlers
      ~f:(fun ~invariant_params ~body conts ->
        if Continuation_handlers.contains_exn_handler conts
        then
          Misc.fatal_errorf
            "Recursive continuation bindings cannot involve exception \
             handlers:@ %a"
            Let_cont.print e;
        let domain = Flambda.Continuation_handlers.domain conts in
        let env, res = flush_delayed_tags ~env ~res in
        let env, res =
          (* See explanation in [To_jsir_static_const.code]: we first reserve
             addresses representing each continuation, so that mutually
             recursive continuations can refer to them. *)
          List.fold_left
            (fun (env, res) k ->
              let res, addr = To_jsir_result.reserve_address res in
              let env = To_jsir_env.add_continuation env k addr in
              env, res)
            (env, res) domain
        in
        let body_env, res = expr ~env ~res body in
        let env = To_jsir_env.with_static_definitions env ~from:body_env in
        let res =
          Continuation.Lmap.fold
            (fun k handler res ->
              Continuation_handler.pattern_match handler
                ~f:(fun params ~handler:cont_body ->
                  let params, env =
                    To_jsir_shared.bound_parameters ~env
                      (Bound_parameters.append invariant_params params)
                  in
                  let addr = To_jsir_env.get_continuation_exn env k in
                  let res =
                    To_jsir_result.new_block_with_addr_exn res ~params ~addr
                  in
                  let _env, res = expr ~env ~res cont_body in
                  res))
            (Flambda.Continuation_handlers.to_map conts)
            res
        in
        env, res)

and apply_expr ~env ~res e =
  (* Pass in any extra arguments for the exception continuation in mutable
     variables. A slightly sad hack, but necessary since [Raise] only has one
     parameter. *)
  let exn_continuation = Apply_expr.exn_continuation e in
  let extra_args = Exn_continuation.extra_args exn_continuation in
  let extra_args, res =
    List.fold_right
      (fun (arg, kind) (args, res) ->
        match Flambda_kind.With_subkind.kind kind with
        | Region | Rec_info -> None :: args, res
        | Value | Naked_number _ ->
          let arg, res = To_jsir_shared.simple ~env ~res arg in
          Some arg :: args, res)
      extra_args ([], res)
  in
  let res =
    assign_extra_args ~env ~res
      (Exn_continuation.exn_handler exn_continuation)
      extra_args
  in
  let continuation =
    match Apply_expr.continuation e with
    | Never_returns ->
      (* The call never returns so the continuation is unreachable. In toplevel
         code, we end with [Raise] because it allows the wasm_of_ocaml toplevel
         splitting function to do its job properly. In function bodies, we keep
         [Return] so that the call remains a tail call. *)
      if To_jsir_env.at_unit_toplevel env then `Raise else `Return
    | Return cont ->
      if Continuation.equal (To_jsir_env.return_continuation env) cont
      then `Return
      else `Branch cont
  in
  let return_var, res =
    To_jsir_result.with_debuginfo_exn res (Apply_expr.dbg e)
      ~event_after:
        (match continuation with
        | `Return | `Raise -> false
        | `Branch _ -> true)
      ~f:(fun res -> apply_expr0 ~env ~res e)
  in
  let return_arity = Apply_expr.return_arity e in
  To_jsir_target.set_kind_if_unset return_var
    (To_jsir_target.result_kind return_arity);
  match continuation with
  | `Return ->
    env, To_jsir_result.end_block_with_last_exn res (Return return_var)
  | `Raise ->
    ( env,
      To_jsir_result.end_block_with_last_exn res (Raise (return_var, `Normal)) )
  | `Branch cont ->
    let addr = To_jsir_env.get_continuation_exn env cont in
    let arity = Apply_expr.return_arity e |> Flambda_arity.cardinal_unarized in
    let return_vars, res =
      match arity with
      | 0 -> [], res
      | 1 -> [return_var], res
      | _ as arity ->
        let return_vars = List.init arity (fun i -> i, Jsir.Var.fresh ()) in
        List.iter2
          (fun (_, var) kind -> Jsir.Var.set_kind var kind)
          return_vars
          (To_jsir_target.result_kinds return_arity);
        let res =
          List.fold_left
            (fun res (i, var) ->
              let field : Jsir.expr = Field (return_var, i, Non_float) in
              To_jsir_result.add_instr_exn res (Let (var, field)))
            res return_vars
        in
        List.map snd return_vars, res
    in
    env, To_jsir_result.end_block_with_last_exn res (Branch (addr, return_vars))

(** Translate the call itself, returning the variable bound to its result. *)
and apply_expr0 ~env ~res e =
  let args = Apply_expr.args e in
  let yielding = Apply_expr.yielding e in
  let closure_args ~res =
    let args, res = To_jsir_shared.simples ~env ~res args in
    To_jsir_shared.args_with_void_placeholders ~res (Apply_expr.args_arity e)
      args
  in
  match Apply_expr.callee e, Apply_expr.call_kind e with
  | Some _, Effect _ ->
    Misc.fatal_error "Received a nonempty callee for effects"
  | ( None,
      ( Function
          { function_call = Indirect_unknown_arity | Indirect_known_arity _ }
      | Method _ | C_call _ ) ) ->
    Misc.fatal_errorf
      "Missing callee for indirect function, method or C call: %a"
      Apply_expr.print e
  | Some callee, Function { function_call } ->
    let args, res = closure_args ~res in
    apply_callee ~env ~res ~callee ~args ~function_call ~yielding
  | None, Function { function_call = Direct code_id } ->
    let args, res = closure_args ~res in
    apply_direct_without_callee ~env ~res ~code_id ~args ~yielding
  | None, Effect effect_ ->
    if List.length args <> 0
    then Misc.fatal_error "Found non-empty argument list for effects";
    (* A continuation is the block [{ stack; last_fiber }], but JSOO's effect
       primitives take the two parts separately. *)
    let use_continuation ~res cont =
      let open Jsir in
      let cont, res = To_jsir_shared.simple ~env ~res cont in
      let last = Var.fresh () in
      let res =
        To_jsir_result.add_instr_exn res
          (Let (last, Field (cont, 1, Non_float)))
      in
      let stack = Var.fresh () in
      let res =
        To_jsir_result.add_instr_exn res
          (Let
             ( stack,
               Prim (Extern ("caml_continuation_use_noexc", None), [Pv cont]) ))
      in
      stack, last, res
    in
    let prim_name, args, res =
      let open Jsir in
      match effect_ with
      | Perform { eff } ->
        let eff, res = To_jsir_shared.simple ~env ~res eff in
        "%perform", [Pv eff], res
      | Reperform { eff; cont; last_fiber } ->
        let eff, res = To_jsir_shared.simple ~env ~res eff in
        let cont, res = To_jsir_shared.simple ~env ~res cont in
        let last_fiber, res = To_jsir_shared.simple ~env ~res last_fiber in
        "%reperform", [Pv eff; Pv cont; Pv last_fiber], res
      | With_stack { valuec; exnc; effc; f; arg } ->
        let valuec, res = To_jsir_shared.simple ~env ~res valuec in
        let exnc, res = To_jsir_shared.simple ~env ~res exnc in
        let effc, res = To_jsir_shared.simple ~env ~res effc in
        let f, res = To_jsir_shared.simple ~env ~res f in
        let arg, res = To_jsir_shared.simple ~env ~res arg in
        "%with_stack", [Pv valuec; Pv exnc; Pv effc; Pv f; Pv arg], res
      | With_stack_preemptible { valuec; exnc; effc; handle_tick; f; arg } ->
        let valuec, res = To_jsir_shared.simple ~env ~res valuec in
        let exnc, res = To_jsir_shared.simple ~env ~res exnc in
        let effc, res = To_jsir_shared.simple ~env ~res effc in
        let handle_tick, res = To_jsir_shared.simple ~env ~res handle_tick in
        let f, res = To_jsir_shared.simple ~env ~res f in
        let arg, res = To_jsir_shared.simple ~env ~res arg in
        ( "%with_stack_preemptible",
          [Pv valuec; Pv exnc; Pv effc; Pv handle_tick; Pv f; Pv arg],
          res )
      | Continue { cont; value } ->
        let stack, last, res = use_continuation ~res cont in
        let value, res = To_jsir_shared.simple ~env ~res value in
        "%continue", [Pv stack; Pv value; Pv last], res
      | Discontinue { cont; exn } ->
        let stack, last, res = use_continuation ~res cont in
        let exn, res = To_jsir_shared.simple ~env ~res exn in
        "%discontinue", [Pv stack; Pv exn; Pv last], res
      | Discontinue_with_backtrace { cont; exn; bt } ->
        let stack, last, res = use_continuation ~res cont in
        let exn, res = To_jsir_shared.simple ~env ~res exn in
        let bt, res = To_jsir_shared.simple ~env ~res bt in
        "%discontinue_with_backtrace", [Pv stack; Pv exn; Pv bt; Pv last], res
    in
    let prim : Jsir.expr = Prim (Extern (prim_name, None), args) in
    let var = Jsir.Var.fresh () in
    let res = To_jsir_result.add_call_exn res (Let (var, prim)) in
    var, res
  | Some callee, Method { obj; kind } ->
    let args, res = closure_args ~res in
    let obj, res = To_jsir_shared.simple ~env ~res obj in
    let field, res = To_jsir_shared.simple ~env ~res callee in
    let res, f =
      match kind with
      | Public -> To_jsir_result.get_public_method res ~obj ~field
      | Self ->
        let methods = Jsir.Var.fresh () in
        let res =
          To_jsir_result.add_instr_exn res
            (Let (methods, Field (obj, 0, Non_float)))
        in
        let f = Jsir.Var.fresh () in
        let res =
          To_jsir_result.add_instr_exn res
            (Let (f, Prim (Array_get, [Pv methods; Pv field])))
        in
        res, f
      | Cached ->
        (* [meth_kind = Cached] generation in Lambda is disabled for non-native
           backends *)
        Misc.fatal_errorf "Found cached method invocation for Apply_expr %a"
          Apply_expr.print e
    in
    apply_fn ~res ~f ~args:(obj :: args) ~exact:false ~yielding
  | Some callee, C_call { fat_ptr_arg_starts; _ } ->
    (match fat_ptr_arg_starts with
    | [] -> ()
    | _ :: _ ->
      Misc.fatal_errorf
        "[@fat_ptr] external arguments are not supported when compiling to \
         JSIR: %a"
        Apply_expr.print e);
    let symbol =
      match Simple.must_be_symbol callee with
      | Some (symbol, _coercion) -> symbol
      | None ->
        Misc.fatal_errorf
          "Expected callee to be a symbol for C calls, instead found %a"
          Simple.print callee
    in
    To_jsir_primitive.extern ~env ~res symbol args

and apply_cont0 ~env ~res apply_cont =
  let args, res =
    To_jsir_shared.simples ~env ~res (Apply_cont.args apply_cont)
  in
  let continuation = Apply_cont.continuation apply_cont in
  (* Continuations might not always have the correct sort, as Flambda doesn't
     use it very much. Checking against the environment should be much more
     robust, and guards us against Flambda bugs. (It's also what [To_cmm]
     does.) *)
  let is_return_continuation =
    Continuation.equal continuation (To_jsir_env.return_continuation env)
  in
  let get_last ~raise_kind_and_exn_handler : Jsir.last * To_jsir_result.t =
    match Continuation.sort continuation with
    | Toplevel_return -> (
      (* There may be several applications of the toplevel return continuation,
         but the module block must be registered only once (the Wasm backend
         exports a global for each registration), so we jump to a single block
         doing the registration (see [unit]). *)
      match args with
      | [module_symbol] ->
        let addr = To_jsir_env.get_continuation_exn env continuation in
        Jsir.Branch (addr, [module_symbol]), res
      | [] | _ :: _ :: _ ->
        Misc.fatal_errorf
          "Expected one argument for the toplevel return continuation:@ %a"
          Apply_cont.print apply_cont)
    | (Return | Normal_or_exn) when is_return_continuation ->
      let arg, res =
        match args with
        | [arg] -> arg, res
        | [] ->
          (* We have to return something - we will ignore this at the
             application site. *)
          let arg = Jsir.Var.fresh () in
          arg, To_jsir_result.add_instr_exn res (Let (arg, Constant Null_))
        | _ :: _ as args ->
          (* We box these back into a regular tuple - we will unbox this at the
             application site. *)
          let args = Array.of_list args in
          let block : Jsir.expr = Block (0, args, Plain_block, Immutable) in
          let arg = Jsir.Var.fresh () in
          arg, To_jsir_result.add_instr_exn res (Let (arg, block))
      in
      Return arg, res
    | Return ->
      Misc.fatal_errorf
        "Apply_cont to %a, which has sort [Return] but is not the return \
         continuation of the function being translated"
        Continuation.print continuation
    | Normal_or_exn | Define_root_symbol -> (
      (* The [Define_root_symbol] continuation acts like a normal continuation,
         since its handler defines the module symbol and then applies the
         [Toplevel_return] continuation. *)
      match raise_kind_and_exn_handler with
      | None ->
        let addr = To_jsir_env.get_continuation_exn env continuation in
        Jsir.Branch (addr, args), res
      | Some (raise_kind, exn_handler) ->
        let raise_kind =
          match (raise_kind : Trap_action.Raise_kind.t) with
          | Regular -> `Normal
          | Reraise -> `Reraise
          | No_trace -> `Notrace
        in
        let exn, extra_args =
          match args with
          | hd :: tl -> hd, tl
          | [] ->
            Misc.fatal_errorf
              "Attempting to call the exception continuation %a with no \
               arguments arguments (should be at least one)"
              Continuation.print continuation
        in
        let res =
          assign_extra_args ~env ~res exn_handler
            (List.map Option.some extra_args)
        in
        let res =
          To_jsir_result.add_event_exn res
            (Apply_cont.debuginfo apply_cont)
            ~pos:`Start
        in
        Raise (exn, raise_kind), res)
  in
  match Apply_cont.trap_action apply_cont with
  | None -> get_last ~raise_kind_and_exn_handler:None
  | Some (Push { exn_handler }) -> (
    let last, res = get_last ~raise_kind_and_exn_handler:None in
    let ({ addr = handler_addr; exn_param = handler_var; extra_args = _ }
          : To_jsir_env.exn_handler) =
      To_jsir_env.get_exn_handler_exn env exn_handler
    in
    match last with
    | Branch cont -> Jsir.Pushtrap (cont, handler_var, (handler_addr, [])), res
    | Return _ | Raise _ | Stop | Cond _ | Switch _ | Pushtrap _ | Poptrap _ ->
      let res, addr = To_jsir_result.new_block res ~params:[] in
      let res = To_jsir_result.end_block_with_last_exn res last in
      Jsir.Pushtrap ((addr, []), handler_var, (handler_addr, [])), res)
  | Some (Pop { exn_handler; raise_kind }) -> (
    let raise_kind_and_exn_handler =
      Option.map (fun r -> r, exn_handler) raise_kind
    in
    let last, res = get_last ~raise_kind_and_exn_handler in
    if Option.is_some raise_kind
    then last, res
    else
      (* [Jsir.Poptrap] always jumps to a block after popping the exception
         handler. If we want to do anything than just [Branch], we should jump
         to a new block that actually does the thing we want. *)
      match last with
      | Branch cont -> Jsir.Poptrap cont, res
      | Return _ | Raise _ | Stop | Cond _ | Switch _ | Pushtrap _ | Poptrap _
        ->
        let res, addr = To_jsir_result.new_block res ~params:[] in
        let res = To_jsir_result.end_block_with_last_exn res last in
        Jsir.Poptrap (addr, []), res)

and apply_cont ~env ~res apply_cont =
  let last, res = apply_cont0 ~env ~res apply_cont in
  env, To_jsir_result.end_block_with_last_exn res last

and switch ~env ~res e =
  let scrutinee, res =
    To_jsir_shared.simple ~env ~res (Switch_expr.scrutinee e)
  in
  let arms = Switch_expr.arms e in
  let domain = Target_ocaml_int.Map.keys arms in
  let min = Target_ocaml_int.Set.min_elt domain |> Target_ocaml_int.to_int in
  let max = Target_ocaml_int.Set.max_elt domain |> Target_ocaml_int.to_int in
  (* Flambda2 allows the domain to be arbitrary non-negative subsets of
     targetint, whereas JSIR requires [0..n].

     We assume that the max value isn't too high, and just pad the out-of-domain
     cases to invalid blocks. *)
  assert (min >= 0);
  (* The out-of-domain cases share a block, which is created when first
     needed. *)
  let (res, _invalid_block), arms =
    Array.fold_left_map
      (fun (res, invalid_block) i ->
        let arm = Target_ocaml_int.Map.find_opt i arms in
        let last, res, invalid_block =
          match arm with
          | Some arm ->
            let action = Switch_arm.action arm in
            let has_delayed_tag =
              List.exists
                (fun arg ->
                  Simple.pattern_match' arg
                    ~var:(fun name ~coercion:_ ->
                      Option.is_some (To_jsir_env.delayed_tag env name))
                    ~symbol:(fun _ ~coercion:_ -> false)
                    ~const:(fun _ -> false))
                (Apply_cont.args action)
            in
            if has_delayed_tag
            then
              let res, addr = To_jsir_result.new_block res ~params:[] in
              let last, res = apply_cont0 ~env ~res action in
              let res = To_jsir_result.end_block_with_last_exn res last in
              (Branch (addr, []) : Jsir.last), res, invalid_block
            else
              let last, res = apply_cont0 ~env ~res action in
              last, res, invalid_block
          | None ->
            let res, addr =
              match invalid_block with
              | Some addr -> res, addr
              | None -> To_jsir_result.new_invalid_switch_block res
            in
            (Branch (addr, []) : Jsir.last), res, Some addr
        in
        match (last : Jsir.last) with
        | Branch cont -> (res, invalid_block), cont
        | Return _ | Raise _ | Stop | Cond _ | Switch _ | Pushtrap _ | Poptrap _
          ->
          let res, addr = To_jsir_result.new_block res ~params:[] in
          let res = To_jsir_result.end_block_with_last_exn res last in
          (res, invalid_block), (addr, []))
      (res, None)
      (Array.init (max + 1)
         (Target_ocaml_int.of_int (To_jsir_target.machine_width ())))
  in
  let last : Jsir.last =
    match Array.length arms with
    | 2 ->
      (* Special case: turn it into if/then/else *)
      Cond (scrutinee, arms.(1), arms.(0))
    | _ -> Switch (scrutinee, arms)
  in
  env, To_jsir_result.end_block_with_last_exn res last

and invalid ~env ~res msg =
  let var = Jsir.Var.fresh () in
  let res =
    To_jsir_result.add_instr_exn res
      (Let
         ( var,
           Prim
             ( Extern ("caml_invalid_expr", None),
               [Pc (To_jsir_target.name_constant msg)] ) ))
  in
  env, To_jsir_result.end_block_with_last_exn res (Raise (var, `Normal))

let unit ~offsets ~all_code ~reachable_names flambda_unit =
  To_jsir_target.set_num_bits ();
  let env =
    To_jsir_env.create
      ~module_symbol:(Flambda_unit.module_symbol flambda_unit)
      ~offsets ~all_code
      ~return_continuation:(Flambda_unit.return_continuation flambda_unit)
      ~exn_continuation:(Flambda_unit.exn_continuation flambda_unit)
  in
  let res = To_jsir_result.create ~reachable_names in
  let res, _addr = To_jsir_result.new_block res ~params:[] in
  let res, return_addr = To_jsir_result.reserve_address res in
  let env =
    To_jsir_env.add_continuation env
      (Flambda_unit.return_continuation flambda_unit)
      return_addr
  in
  let _env, res = expr ~env ~res (Flambda_unit.body flambda_unit) in
  let res =
    let module_block = Jsir.Var.fresh () in
    let res =
      To_jsir_result.new_block_with_addr_exn res ~params:[module_block]
        ~addr:return_addr
    in
    let module_name =
      Flambda_unit.module_symbol flambda_unit
      |> Symbol.compilation_unit |> To_jsir_result.compilation_unit_name
    in
    let res =
      To_jsir_result.add_instr_exn res
        (Let
           ( Jsir.Var.fresh (),
             Prim
               ( Extern ("caml_register_global", None),
                 [Pv module_block; Pc (To_jsir_target.name_constant module_name)]
               ) ))
    in
    To_jsir_result.end_block_with_last_exn res Stop
  in
  let program = To_jsir_result.to_program_exn res in
  Jsir.invariant program.program;
  program
