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

(** Bind a fresh variable to the result of translating [simple] into JSIR, and
    map [fvar] to this new variable in the environment. *)
let create_let_simple ~env ~res fvar simple =
  Simple.pattern_match' simple
    ~var:(fun name ~coercion:_ ->
      let env =
        To_jsir_env.add_var_alias_of_var_exn env ~var:fvar ~alias_of:name
      in
      env, res)
    ~symbol:(fun symbol ~coercion:_ ->
      To_jsir_env.add_var_alias_of_symbol_exn env ~res ~var:fvar
        ~alias_of:symbol)
    ~const:(fun const ->
      let expr = Jsir.Constant (To_jsir_shared.reg_width_const const) in
      To_jsir_shared.bind_expr_to_var ~env ~res fvar expr)

(** Bind a fresh variable to the result of translating [prim] into JSIR, and map
    [fvar] to this new variable in the environment. *)
let create_let_prim ~env ~res fvar prim =
  let jvar, env, res = To_jsir_primitive.primitive ~env ~res prim in
  match jvar with
  | None -> env, res
  | Some jvar -> To_jsir_env.add_var env fvar jvar, res

(** Apply the function pointed to by the variable in [f] with [args], bind the
    [results] values it returns to variables, and return the variables and the
    result. *)
let apply_fn ~res ~f ~args ~exact ~(yielding : Apply_expr.Yielding.t) ~results =
  let yielding : Jsir.yielding_kind =
    match yielding with May_yield -> May_yield | Unyielding -> Unyielding
  in
  let apply : Jsir.apply = { f; args; exact; yielding } in
  let vars = List.init results (fun _ -> Jsir.Var.fresh ()) in
  let instr : Jsir.instr =
    match vars with
    | [var] -> Let (var, Apply apply)
    | [] | _ :: _ :: _ -> Let_multi (vars, Multi_apply apply)
  in
  let res = To_jsir_result.add_call_exn res instr in
  vars, res

(** Bind fresh variables to the fields of the block [var], which holds the
    [results] values of a call that cannot return several values. *)
let fields_of_result ~res var ~results =
  match results with
  | 1 -> [var], res
  | _ ->
    let vars = List.init results (fun _ -> Jsir.Var.fresh ()) in
    let res, _ =
      List.fold_left
        (fun (res, i) var' ->
          let field : Jsir.expr = Field (var, i, Non_float) in
          To_jsir_result.add_instr_exn res (Let (var', field)), i + 1)
        (res, 0) vars
    in
    vars, res

(** Call the code [code_id] directly, bind the [results] values it returns to
    variables, and return the variables and the result. *)
let apply_code ~env ~res ~code_id ~closure ~args ~results =
  let ( ({ code_var; arity; results = code_results; loc = _ } :
          To_jsir_result.code),
        res ) =
    To_jsir_env.get_code_exn env ~res code_id
  in
  if List.compare_length_with args arity <> 0
  then
    Misc.fatal_errorf "Direct call of %a, of arity %d, with %d arguments"
      Code_id.print code_id arity (List.length args);
  if results <> code_results
  then
    (* The return arity of the call is not the result arity of the code: the
       call is in unreachable code (Simplify replaces such a call with
       [Invalid]). *)
    let message =
      To_jsir_target.name_constant "direct call with the wrong return arity"
    in
    let invalid : Jsir.expr =
      Prim (Extern ("caml_invalid_expr", None), [Pc message])
    in
    let var = Jsir.Var.fresh () in
    let res = To_jsir_result.add_instr_exn res (Let (var, invalid)) in
    fields_of_result ~res var ~results
  else
    let apply : Jsir.apply_code = { code = code_var; closure; args } in
    let vars = List.init results (fun _ -> Jsir.Var.fresh ()) in
    let instr : Jsir.instr =
      match vars with
      | [var] -> Let (var, Apply_code apply)
      | [] | _ :: _ :: _ -> Let_multi (vars, Multi_apply_code apply)
    in
    let res = To_jsir_result.add_call_exn res instr in
    vars, res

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

let apply_code_directly ~env ~res ~code_id ~callee ~args ~results =
  let closure, res = closure_of_direct_call ~env ~res ~code_id ~callee in
  apply_code ~env ~res ~code_id ~closure ~args ~results

(* Cross-unit direct calls with a callee go through the closure when possible so
   the defining unit does not have to export the code. *)
let is_called_as_code ~env code_id =
  Current_unit.is_current (Code_id.get_compilation_unit code_id)
  || To_jsir_env.closures_cannot_be_applied
       (To_jsir_env.code_metadata_exn env code_id)

let apply_callee ~env ~res ~callee ~args
    ~(function_call : Call_kind.Function_call.t) ~yielding ~results =
  let apply_closure ~exact =
    let f, res = To_jsir_shared.simple ~env ~res callee in
    apply_fn ~res ~f ~args ~exact ~yielding ~results
  in
  match function_call, Clflags.jsir_target_exn () with
  | Direct code_id, Wasm when is_called_as_code ~env code_id ->
    apply_code_directly ~env ~res ~code_id ~callee:(Some callee) ~args ~results
  | (Direct _ | Indirect_known_arity _), (Js | Wasm) ->
    apply_closure ~exact:true
  | Indirect_unknown_arity, (Js | Wasm) -> apply_closure ~exact:false

let apply_direct_without_callee ~env ~res ~code_id ~args ~yielding ~results =
  match Clflags.jsir_target_exn () with
  | Js ->
    let ({ closure;
           addr = _;
           params = _;
           closure_bound_with_code = _;
           hint = _;
           loc = _;
           results = _
         }
          : To_jsir_env.code_id) =
      To_jsir_env.get_code_id_exn env code_id
    in
    apply_fn ~res ~f:closure ~args ~exact:true ~yielding ~results
  | Wasm ->
    (* A unit inlining this body will also have no callee and must call
       [code_id] via [Apply_code], so export it. *)
    let res =
      if To_jsir_env.in_exported_code env
      then To_jsir_result.export_code res code_id
      else res
    in
    apply_code_directly ~env ~res ~code_id ~callee:None ~args ~results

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
    ~num_occurrences_of_bound_vars:_ ~body =
  let env, res =
    match bound_pattern, Let.defining_expr e with
    | Singleton v, Simple s ->
      let fvar = Bound_var.var v in
      create_let_simple ~env ~res fvar s
    | Singleton v, Prim (p, dbg) ->
      let fvar = Bound_var.var v in
      To_jsir_result.with_debuginfo_exn res dbg ~event_after:true ~f:(fun res ->
          create_let_prim ~env ~res fvar p)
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
            (Let (var, Block (0, [| null |], NotArray, Maybe_mutable))))
        res extra_args_boxed
    in
    extra_args_boxed, res
  in
  (* A note on evaluation order: let_cont k = [handler] in [body] should be more
     interpreted like [body] where k = [handler], and control flow flows from
     [body] to [handler]. While variables aren't captured in continuations and
     must be passed explicitly, symbols defined in [body] are scoped in
     [handler].

     Hence, we translate [body] before [handler], but make sure that the name
     [k] exists in the environment before translating [body] so that we can use
     it. *)
  match e with
  | Non_recursive
      { handler;
        num_free_occurrences = _;
        is_applied_with_traps = _;
        can_be_lifted = _
      } ->
    Non_recursive_let_cont_handler.pattern_match handler ~f:(fun k ~body ->
        let handler = Non_recursive_let_cont_handler.handler handler in
        Continuation_handler.pattern_match handler
          ~f:(fun params ~handler:cont_body ->
            let params, env = To_jsir_shared.bound_parameters ~env params in
            let res, addr = To_jsir_result.reserve_address res in
            let env, res =
              match Continuation_handler.is_exn_handler handler with
              | false ->
                let env = To_jsir_env.add_continuation env k addr in
                (* CR selee: we keep the environment because we need the symbols
                   defined there, but really there should be a way to flush
                   variables out of the environment to respect flambda scoping
                   invariants *)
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
        let env, res = expr ~env ~res body in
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
  let return_vars, res =
    To_jsir_result.with_debuginfo_exn res (Apply_expr.dbg e)
      ~event_after:
        (match continuation with
        | `Return | `Raise -> false
        | `Branch _ -> true)
      ~f:(fun res -> apply_expr0 ~env ~res e)
  in
  match continuation with
  | `Return -> (
    match return_vars with
    | _ when List.compare_length_with return_vars (To_jsir_env.results env) <> 0
      ->
      (* A call that never returns need not have the return arity of the
         function being translated. *)
      invalid ~env ~res "A call that never returns has returned"
    | [return_var] ->
      env, To_jsir_result.end_block_with_last_exn res (Return return_var)
    | [] | _ :: _ :: _ ->
      env, To_jsir_result.end_block_with_last_exn res (Return_multi return_vars)
    )
  | `Raise -> (
    match return_vars with
    | [] -> Misc.fatal_error "A call has no result variables"
    | return_var :: _ ->
      (* The call never returns, so it does not matter which of its results we
         raise. *)
      ( env,
        To_jsir_result.end_block_with_last_exn res (Raise (return_var, `Normal))
      ))
  | `Branch cont ->
    let addr = To_jsir_env.get_continuation_exn env cont in
    let return_vars =
      match Apply_expr.return_arity e |> Flambda_arity.cardinal_unarized with
      | 0 ->
        (* The call returned a dummy value, which we ignore. *)
        []
      | _ -> return_vars
    in
    env, To_jsir_result.end_block_with_last_exn res (Branch (addr, return_vars))

(** Translate the call itself, returning the variables bound to its results: as
    many as [To_jsir_shared.results_of_arity] says. *)
and apply_expr0 ~env ~res e =
  let args = Apply_expr.args e in
  let yielding = Apply_expr.yielding e in
  let results = To_jsir_shared.results_of_arity (Apply_expr.return_arity e) in
  let apply_fn = apply_fn ~results in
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
    let args, res = To_jsir_shared.simples ~env ~res args in
    apply_callee ~env ~res ~callee ~args ~function_call ~yielding ~results
  | None, Function { function_call = Direct code_id } ->
    let args, res = To_jsir_shared.simples ~env ~res args in
    apply_direct_without_callee ~env ~res ~code_id ~args ~yielding ~results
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
    fields_of_result ~res var ~results
  | Some callee, Method { obj; kind } ->
    let args, res = To_jsir_shared.simples ~env ~res args in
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
    (* A stub returns several values in a block. *)
    let var, res = To_jsir_primitive.extern ~env ~res symbol args in
    fields_of_result ~res var ~results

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
    | Toplevel_return ->
      let module_symbol =
        match args with
        | [arg] -> arg
        | [] | _ :: _ :: _ ->
          Misc.fatal_errorf
            "Expected one argument for the toplevel return continuation:@ %a"
            Apply_cont.print apply_cont
      in
      let compilation_unit =
        To_jsir_env.module_symbol env |> Symbol.compilation_unit
      in
      let module_name = To_jsir_result.compilation_unit_name compilation_unit in
      let var = Jsir.Var.fresh () in
      let res =
        To_jsir_result.add_instr_exn res
          (Jsir.Let
             ( var,
               Prim
                 ( Extern ("caml_register_global", None),
                   [ Pv module_symbol;
                     Pc (To_jsir_target.name_constant module_name) ] ) ))
      in
      Stop, res
    | (Return | Normal_or_exn) when is_return_continuation -> (
      match args with
      | [arg] -> Return arg, res
      | [] ->
        (* We have to return something - we will ignore this at the application
           site. *)
        let arg = Jsir.Var.fresh () in
        Return arg, To_jsir_result.add_instr_exn res (Let (arg, Constant Null_))
      | _ :: _ :: _ ->
        (* One value for each unarised result, which the application site binds
           with [Let_multi]. *)
        Return_multi args, res)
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
    | Return _ | Return_multi _ | Raise _ | Stop | Cond _ | Switch _
    | Pushtrap _ | Poptrap _ ->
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
      | Return _ | Return_multi _ | Raise _ | Stop | Cond _ | Switch _
      | Pushtrap _ | Poptrap _ ->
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
            let last, res = apply_cont0 ~env ~res (Switch_arm.action arm) in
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
        | Return _ | Return_multi _ | Raise _ | Stop | Cond _ | Switch _
        | Pushtrap _ | Poptrap _ ->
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
  let _env, res = expr ~env ~res (Flambda_unit.body flambda_unit) in
  let program = To_jsir_result.to_program_exn res in
  Jsir.invariant program.program;
  program
