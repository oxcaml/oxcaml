(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                 et al.                                 *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*   Copyright 2024--2026 Jane Street Group LLC.                          *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Int_replace_polymorphic_compare

[@@@ocaml.warning "+a-40-41-42"]

(** Cmm → SSA conversion.

    Walks a [Cmm.fundecl] in expression order, emitting into an
    [under_construction Ssa.Unselected.graph], whose instructions hold [Cmm]
    operations and constants ({!Ssa.Cmm_op}), which {!Ssa_selection} lowers
    later. Calls and branch conditions, which shape the control flow of the
    graph, are chosen here, by {!Cfg_selectgen}.

    The order of evaluation is that of {!Cfg_selectgen}, including the deferral
    of simple subexpressions by [Select_utils.emit_parts_list], which
    {!Ssa_selection} relies on to see the same operand trees.

    Trap handling: [Cexit]'s trap actions are emitted as [Push_trap] /
    [Pop_trap] body instructions. In contrast to {!Cfg_selectgen}, we do not
    compute trap stacks and trap continuations, relying on the SSA machinery to
    do this automatically instead.

    Also in contrast to Cfg_selectgen, we do not emit tail calls.
    {!Ssa_tail_call} later rewrites call+return patterns into a self-recursive
    [Continue (Goto entry)] back-edge or a tail [Call] (continuation [Return])
    when possible. The [Capply]'s [region_close] is forwarded as the
    [Call.nontail] flag so [@nontail] annotations can suppress the rewrite. *)

module SU = Select_utils
module V = Backend_var
module VP = Backend_var.With_provenance
module Sel = Cfg_selectgen.Make (Cfg_selection)
module Or_never_returns = SU.Or_never_returns
open! Or_never_returns.Syntax
module Cmm_constant = Ssa.Cmm_constant
module Cmm_op = Ssa.Cmm_op
module Ssa = Ssa.Unselected
open Ssa.Export

type block = under_construction Block.t

type value = under_construction Ssa.Value.t

type result = value array Or_never_returns.t

(* The let-bindings recorded for [Ssa_selection.cmm_lets], and the instructions
   they are recorded for. *)
type lets =
  { bindings :
      ( under_construction,
        under_construction Instruction.Id.t list option )
      Instruction.Id.Tbl.t;
    mutable bodies : under_construction Instruction.Id.t list
  }

type env =
  { graph : under_construction Ssa.graph;
    lets : lets;
    vars : value array V.Map.t;
    static_exceptions : block Static_label.Map.t;
    (* Set while emitting the body of a [Ccatch] handler marked [is_cold], so
       that every block created for it is marked cold. *)
    cold : bool
  }

let env_find v env =
  try V.Map.find v env.vars
  with Not_found -> Misc.fatal_errorf "Ssa_of_cmm: unbound var %a" V.print v

let env_add v instrs env =
  { env with vars = V.Map.add (VP.var v) instrs env.vars }

let emit_op env c op dbg typ args = Cursor.emit_op env.graph c op dbg typ args

let emit_constant env c (const : Cmm_constant.t) dbg : result =
  Ok (emit_op env c (Constant const) dbg (Cmm_constant.machtype const) [||])

let finish_block env c ~dbg term = Cursor.finish_block env.graph c ~dbg term

let continue continuation args =
  Terminator.Continue
    { continuation; args = Array.map (fun arg -> Terminator.Arg arg) args }

let new_block env ~params ~entry_dbg =
  Block.create env.graph ~params ~cold:env.cold ~handler_dbg:Debuginfo.none
    ~entry_dbg

(* Matches [Cfg_selectgen.mark_sub_cfg_as_cold], including its gating on
   [-cfg-block-layout]: a block is cold iff it is emitted lexically inside the
   body of at least one cold handler. *)
let handler_is_cold (handler : Cmm.static_handler) =
  handler.is_cold && !Oxcaml_flags.cfg_block_layout

let branch_is_cold (branch : Branch_annotations.t) =
  Likelihood.is_cold (Branch_annotations.likelihood branch)
  && !Oxcaml_flags.cfg_block_layout

let emit_name_for_debugger env c v args =
  match VP.provenance v with
  | None -> ()
  | Some _ as provenance ->
    let (_ : value array) =
      emit_op env c
        (Name_for_debugger
           { ident = VP.var v;
             which_parameter =
               Cfg_selectgen.which_parameter_of_provenance provenance;
             provenance
           })
        Debuginfo.none [||] args
    in
    ()

(* Record [Clet (v, e1, e2)] for [Ssa_selection.cmm_lets], given the values
   [bound] of [e1] and [body] of [e2]. *)
let record_let lets v (e1 : Cmm.expression) ~(bound : value array)
    ~(body : value array) =
  match[@warning "-fragile-match"] body with
  | [| Res ({ id = body; name = None; _ }, 0) |] ->
    let bindings =
      match Instruction.Id.Tbl.find_opt lets.bindings body with
      | Some bindings -> bindings
      | None ->
        lets.bodies <- body :: lets.bodies;
        Some []
    in
    let bindings =
      match[@warning "-fragile-match"] e1, bound with
      | Cvar _, _ -> bindings
      | _, [| Res ({ id; name = Some name; _ }, 0) |]
        when V.same name (VP.var v) && Option.is_none (VP.provenance v) ->
        Option.map (List.cons id) bindings
      | _, _ -> None
    in
    Instruction.Id.Tbl.replace lets.bindings body bindings
  | _ -> ()

let bind_let env c v args =
  let env = env_add v args env in
  let name = VP.var v in
  Array.iter (fun i -> Value.set_name i name) args;
  emit_name_for_debugger env c v args;
  env

let emit_branch env c (test : Operation.test) rarg ~dbg ~true_block ~false_block
    =
  let (condition : Cmm_op.condition), args, negate =
    match test with
    | Itruetest -> Int_comparison_imm (Cne, 0), [| rarg.(0) |], false
    | Ifalsetest -> Int_comparison_imm (Ceq, 0), [| rarg.(0) |], false
    | Iinttest cmp -> Int_comparison cmp, rarg, false
    | Iinttest_imm (cmp, n) ->
      Int_comparison_imm (cmp, n), [| rarg.(0) |], false
    | Ifloattest (width, cmp) -> Float_comparison (width, cmp), rarg, false
    | Ioddtest -> Is_odd, [| rarg.(0) |], false
    | Ieventest -> Is_odd, [| rarg.(0) |], true
  in
  let index = (emit_op env c (Condition condition) dbg Cmm.typ_int args).(0) in
  (* A boolean branch is a two-target switch: [targets.(0)] is the false edge,
     [targets.(1)] the true edge. The condition is always 0 or 1. *)
  let targets =
    if negate
    then [| true_block; false_block |]
    else [| false_block; true_block |]
  in
  finish_block env c ~dbg (Switch { index; targets })

let rec emit_parts_list env c exp_list :
    (Cmm.expression list * env) Or_never_returns.t =
  SU.emit_parts_list ~effects_of:Sel.effects_of
    ~is_simple_expr:Sel.is_simple_expr
    ~emit:(fun env exp -> emit env c exp ~tail:false)
    ~bind_result:(fun env id r -> { env with vars = V.Map.add id r env.vars })
    env exp_list

and emit_tuple env c exp_list : result =
  let rec emit_list : Cmm.expression list -> value array list Or_never_returns.t
      = function
    | [] -> Ok []
    | exp :: rem ->
      let* loc_rem = emit_list rem in
      let* loc_exp = emit env c exp ~tail:false in
      Ok (loc_exp :: loc_rem)
  in
  let* l = emit_list exp_list in
  Ok (Array.concat l)

and emit env c (exp : Cmm.expression) ~tail : result =
  let* r =
    match exp with
    | Clet (v, e1, e2) ->
      let* r1 = emit env c e1 ~tail:false in
      let env = bind_let env c v r1 in
      let* r2 = emit env c e2 ~tail in
      record_let env.lets v e1 ~bound:r1 ~body:r2;
      Ok r2
    (* CR ttebbi: Unlike [Cfg_selectgen], we drop the phantom let instead of
       recording the variable it brings into scope. We should track the in-scope
       phantom set in the SSA graph (see [Cfg_of_ssa.make_instr]). *)
    | Cphantom_let (_var, _defining_expr, body) -> emit env c body ~tail
    | Cname_for_debugger (var, body) ->
      (* In tail position [body] never returns here, so no naming op is emitted,
         matching [Cfg_selectgen.emit_tail]. *)
      let* r = emit env c body ~tail in
      emit_name_for_debugger env c var r;
      Ok r
    | Csequence (e1, e2) ->
      let* _ = emit env c e1 ~tail:false in
      emit env c e2 ~tail
    | Cifthenelse (econd, ifso_dbg, ifso_p, eif, ifnot_dbg, ifnot_p, eelse, dbg)
      ->
      emit_ifthenelse env c ~tail econd ~ifso_dbg ifso_p eif ~ifnot_dbg ifnot_p
        eelse ~dbg
    | Cswitch (esel, index, ecases, dbg) ->
      emit_switch env c ~tail esel index ecases ~dbg
    | Ccatch (_, [], e1) -> emit env c e1 ~tail
    | Ccatch (_flag, handlers, body) -> emit_catch env c ~tail handlers body
    (* Leaf expressions *)
    | Cconst_int (n, dbg) -> emit_constant env c (Int n) dbg
    | Cconst_natint (n, dbg) -> emit_constant env c (Natint n) dbg
    | Cconst_float32 (n, dbg) -> emit_constant env c (Float32 n) dbg
    | Cconst_float (n, dbg) -> emit_constant env c (Float n) dbg
    | Cconst_vec128 (bits, dbg) -> emit_constant env c (Vec128 bits) dbg
    | Cconst_vec256 (bits, dbg) -> emit_constant env c (Vec256 bits) dbg
    | Cconst_vec512 (bits, dbg) -> emit_constant env c (Vec512 bits) dbg
    | Cconst_mask (bits, dbg) -> emit_constant env c (Mask bits) dbg
    | Cconst_symbol (sym, dbg) -> emit_constant env c (Symbol sym) dbg
    | Cvar v -> Ok (env_find v env)
    | Ctuple [] -> Ok [||]
    | Ctuple exp_list ->
      let* simple_list, ext_env = emit_parts_list env c exp_list in
      emit_tuple ext_env c simple_list
    | Cop (Craise k, args, dbg) ->
      let* r = emit_tuple env c args in
      finish_block env c ~dbg (continue (Raise k) r);
      Never_returns
    | Cop (Ctuple_field (field, fields_layout), [arg], _dbg) ->
      let* loc_exp = emit env c arg ~tail:false in
      let flat_size a =
        Array.fold_left (fun acc t -> acc + Array.length t) 0 a
      in
      assert (Array.length loc_exp = flat_size fields_layout);
      let before = Array.sub fields_layout 0 field in
      let size_before = flat_size before in
      Ok (Array.sub loc_exp size_before (Array.length fields_layout.(field)))
    | Cop
        ( (( Ctuple_field _ | Caddi | Csubi | Cmuli | Cdivi _ | Cmodi _
           | Caddi128 | Csubi128 | Cand | Cor | Cxor | Cnot | Clsl | Clsr | Casr
           | Cclz | Cctz | Cpopcnt | Caddv | Cadda | Cadd_pointer | Cpackf32
           | Cbeginregion | Cendregion | Cdls_get | Ctls_get | Cdomain_index
           | Cthread_self_id | Cpoll | Cpause | Capply _ | Cextcall _ | Cload _
           | Calloc (_, _)
           | Cstore (_, _)
           | Cmulhi _ | Cmuli64 _ | Cbswap _ | Ccsel _ | Cprefetch _ | Catomic _
           | Ccmpi _ | Cnegf _ | Cabsf _ | Caddf _ | Csubf _ | Cmulf _ | Cdivf _
           | Creinterpret_cast _ | Cstatic_cast _
           | Ccmpf (_, _)
           | Cprobe _ | Cprobe_is_enabled _ | Copaque _ ) as op),
          args,
          dbg ) ->
      emit_expr_op env c ~tail op args dbg
    | Cexit (lbl, args, traps) -> emit_expr_exit env c lbl args traps
    | Cinvalid { message; symbol } -> emit_invalid env c message symbol
  in
  if tail
  then (
    finish_block env c ~dbg:Debuginfo.none (continue Return r);
    Never_returns)
  else Ok r

and emit_invalid env c message symbol =
  let arg_expr = Cmm.Cconst_symbol (symbol, Debuginfo.none) in
  let* arg_instrs = emit_tuple env c [arg_expr] in
  let function_info = Ssa.function_info env.graph in
  let current_function_is_check_enabled =
    Zero_alloc_checker.is_check_enabled function_info.codegen_options
      function_info.sym_name function_info.dbg
  in
  if current_function_is_check_enabled
  then (
    let cont_block =
      new_block env ~params:Cmm.typ_int ~entry_dbg:Debuginfo.none
    in
    finish_block env c ~dbg:Debuginfo.none
      (Invalid { message; args = arg_instrs; continuation = Some cont_block });
    Cursor.move c ~new_pos:cont_block;
    Ok (Block.params cont_block))
  else (
    finish_block env c ~dbg:Debuginfo.none
      (Invalid { message; args = arg_instrs; continuation = None });
    Never_returns)

and emit_call env c ~ty ~nontail (new_op : Cfg.terminator) arg_instrs dbg :
    result =
  let may_raise = Cfg.can_raise_terminator new_op in
  let call_returning_to op (ty : Cmm.machtype) : result =
    let cont_block = new_block env ~params:ty ~entry_dbg:Debuginfo.none in
    finish_block env c ~dbg
      (Call
         { op;
           args = arg_instrs;
           continuation = Goto cont_block;
           may_raise;
           nontail
         });
    Cursor.move c ~new_pos:cont_block;
    Ok (Block.params cont_block)
  in
  let call_no_return op : result =
    finish_block env c ~dbg
      (Call
         { op;
           args = arg_instrs;
           continuation = Unreachable;
           may_raise;
           nontail
         });
    Never_returns
  in
  match new_op with
  | Call { op = Direct sym; _ } -> call_returning_to (Direct sym) ty
  | Call { op = Indirect candidates; _ } ->
    call_returning_to (Indirect candidates) ty
  | Prim { op = External ({ ty_res; _ } as ext_call); _ } ->
    call_returning_to (External ext_call) ty_res
  | Prim { op = Probe { name; handler_code_sym; enabled_at_init }; _ } ->
    call_returning_to (Probe { name; handler_code_sym; enabled_at_init }) ty
  | Call_no_return (Direct sym) -> call_no_return (Direct sym)
  | Call_no_return (Indirect candidates) -> call_no_return (Indirect candidates)
  | External_call_no_return ext_call -> call_no_return (External ext_call)
  | Never | Return | Always _ | Parity_test _ | Truth_test _ | Float_test _
  | Int_test _ | Switch _ | Raise _ | Tailcall_self _ | Tailcall_func _
  | Invalid _ ->
    Misc.fatal_errorf "Ssa_of_cmm: unexpected terminator (%a)"
      (Printcfg.terminator_desc ~sep:"")
      new_op

and emit_expr_op env c ~tail (op : Cmm.operation) args dbg : result =
  let* simple_args, env = emit_parts_list env c args in
  let ty = SU.oper_result_type op in
  let emit_cmm_operation () =
    let* arg_instrs = emit_tuple env c simple_args in
    Ok (emit_op env c (Operation op) dbg ty arg_instrs)
  in
  match op with
  | Capply _ | Cextcall _ | Cprobe _ -> (
    (* Whether the operation is a call is decided by [Cfg_selectgen], as in the
       legacy pipeline. Builtins that it turns into instructions are selected
       again by [Ssa_selection]. *)
    match Sel.select_operation op simple_args dbg ~label_after:Label.none with
    | Terminator term, new_args ->
      let* arg_instrs = emit_tuple env c new_args in
      let nontail =
        match[@warning "-fragile-match"] op with
        | Capply { region; returns; _ } -> (
          match (region : Lambda.region_close) with
          | Rc_normal ->
            (* A call that never returns gets an [Unreachable] continuation,
               which [Ssa_tail_call] can turn into a tail call. Only allow this
               in tail position, matching [Cfg_selectgen.emit_tail]. *)
            not (returns || tail)
          | Rc_nontail -> true
          | Rc_close_at_apply ->
            Misc.fatal_error
              "Rc_close_at_apply should have been lowered by Flambda2")
        | _ -> false
      in
      emit_call env c ~ty ~nontail term arg_instrs dbg
    | Basic _, _ -> emit_cmm_operation ())
  | Cload _ | Calloc _ | Cstore _ | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _
  | Cmodi _ | Caddi128 | Csubi128 | Cmuli64 _ | Cand | Cor | Cxor | Cnot | Clsl
  | Clsr | Casr | Cbswap _ | Ccsel _ | Cclz | Cctz | Cpopcnt | Cprefetch _
  | Catomic _ | Ccmpi _ | Caddv | Cadda | Cnegf _ | Cabsf _ | Caddf _ | Csubf _
  | Cmulf _ | Cdivf _ | Cpackf32 | Creinterpret_cast _ | Cstatic_cast _
  | Ccmpf _ | Cprobe_is_enabled _ | Copaque _ | Cbeginregion | Cendregion
  | Cdls_get | Ctls_get | Cdomain_index | Cthread_self_id | Cpoll | Cpause ->
    emit_cmm_operation ()
  | Craise _ | Ctuple_field _ ->
    Misc.fatal_errorf "Ssa_of_cmm: unexpected operation %s"
      (Printcmm.operation dbg op)

and emit_ifthenelse env c ~tail econd ~ifso_dbg ifa eif ~ifnot_dbg elsea eelse
    ~dbg : result =
  let dbg = SU.dbg_of_test econd dbg in
  let cond, earg = Sel.select_condition econd in
  let* rarg = emit env c earg ~tail:false in
  let then_env = if branch_is_cold ifa then { env with cold = true } else env in
  let else_env =
    if branch_is_cold elsea then { env with cold = true } else env
  in
  let then_block = new_block then_env ~params:[||] ~entry_dbg:ifso_dbg in
  let else_block = new_block else_env ~params:[||] ~entry_dbg:ifnot_dbg in
  emit_branch env c cond rarg ~dbg ~true_block:then_block
    ~false_block:else_block;
  let then_c = Cursor.start then_block in
  let r_then = emit then_env then_c eif ~tail in
  let else_c = Cursor.start else_block in
  let r_else = emit else_env else_c eelse ~tail in
  join env c [| r_then, then_c; r_else, else_c |]

and emit_switch env c ~tail esel index ecases ~dbg : result =
  let* rsel = emit env c esel ~tail:false in
  let case_blocks =
    Array.map
      (fun (_case_expr, case_dbg, annots) ->
        let env =
          if branch_is_cold annots then { env with cold = true } else env
        in
        new_block env ~params:[||] ~entry_dbg:case_dbg)
      ecases
  in
  let targets = Array.map (fun idx -> case_blocks.(idx)) index in
  let index =
    assert (Array.length rsel = 1);
    rsel.(0)
  in
  finish_block env c ~dbg (Switch { index; targets });
  let case_results =
    Array.mapi
      (fun i (case_expr, _dbg, _) ->
        let case_c = Cursor.start case_blocks.(i) in
        emit env case_c case_expr ~tail, case_c)
      ecases
  in
  join env c case_results

and emit_catch env c ~tail handlers body : result =
  (* Create one block per handler up front to also support mutually recursive
     handlers. All handlers are emitted unconditionally, the SSA graph builder
     will drop unreachable blocks. *)
  let static_exceptions, handler_blocks =
    List.fold_left_map
      (fun static_exceptions (handler : Cmm.static_handler) ->
        let Cmm.{ label = nfail; params; dbg; _ } = handler in
        let types = params |> List.map (fun (_id, ty) -> ty) |> Array.concat in
        let handler_block =
          Block.create env.graph ~params:types
            ~cold:(env.cold || handler_is_cold handler)
            ~handler_dbg:dbg ~entry_dbg:Debuginfo.none
        in
        ( Static_label.Map.add nfail handler_block static_exceptions,
          handler_block ))
      env.static_exceptions handlers
  in
  let env = { env with static_exceptions } in
  let r_body = emit env c body ~tail in
  let translate_handler (handler : Cmm.static_handler)
      (handler_block : under_construction Block.t) =
    let c = Cursor.start handler_block in
    (* Bind each handler param to its slice of the flattened block params;
       [bind_let] also sets the param names and emits the [Name_for_debugger]
       markers. *)
    let handler_env, _ =
      List.fold_left
        (fun (env, param_idx) (id, ty) ->
          let n = Array.length ty in
          let proj_instrs =
            Array.init n (fun i -> Block.param handler_block (param_idx + i))
          in
          bind_let env c id proj_instrs, param_idx + n)
        ({ env with cold = Block.cold handler_block }, 0)
        handler.params
    in
    emit handler_env c handler.body ~tail, c
  in
  let handler_results = List.map2 translate_handler handlers handler_blocks in
  join env c (Array.of_list ((r_body, c) :: handler_results))

and find_handler env handler_id : block =
  try Static_label.Map.find handler_id env.static_exceptions
  with Not_found ->
    Misc.fatal_errorf "Ssa_of_cmm: unbound trap handler %a" Static_label.format
      handler_id

and emit_trap_actions env c traps =
  traps
  |> List.iter (fun (trap : Cmm.trap_action) ->
      match trap with
      | Push handler_id ->
        Cursor.emit_push_trap c ~handler:(find_handler env handler_id)
      | Pop handler_id ->
        Cursor.emit_pop_trap c ~handler:(find_handler env handler_id))

and emit_expr_exit env c (lbl : Cmm.exit_label) args traps : result =
  let* simple_list, ext_env = emit_parts_list env c args in
  match lbl with
  | Lbl nfail ->
    let* src = emit_tuple ext_env c simple_list in
    let handler = find_handler env nfail in
    emit_trap_actions env c traps;
    finish_block env c ~dbg:Debuginfo.none (continue (Goto handler) src);
    Never_returns
  | Return_lbl ->
    let* src = emit_tuple ext_env c simple_list in
    emit_trap_actions env c traps;
    finish_block env c ~dbg:Debuginfo.none (continue Return src);
    Never_returns

(* Join a set of branches (each with its own end-cursor) into a fresh block. [c]
   is left pointing at the joined block, or unchanged if no branch returns. *)
and join env c (results : (result * Cursor.t) array) : result =
  let join_info = ref None in
  results
  |> Array.iter (fun ((r, _) : result * Cursor.t) ->
      match r with
      | Never_returns -> ()
      | Ok instrs -> (
        let types = Array.map Value.typ instrs in
        match !join_info with
        | None -> join_info := Some types
        | Some prev ->
          (* Different paths may produce values of compatible but distinct
             machtype components. Pick the least upper bound so the joined
             block's param types accommodate every incoming arm. *)
          assert (Array.length prev = Array.length types);
          let lub = Array.map2 Cmm.lub_component prev types in
          join_info := Some lub));
  match !join_info with
  | None -> Never_returns
  | Some join_types ->
    let join_block =
      new_block env ~params:join_types ~entry_dbg:Debuginfo.none
    in
    results
    |> Array.iter (fun ((r, c_branch) : result * Cursor.t) ->
        match r with
        | Never_returns -> ()
        | Ok instrs ->
          finish_block env c_branch ~dbg:Debuginfo.none
            (continue (Goto join_block) instrs));
    Cursor.move c ~new_pos:join_block;
    Ok (Block.params join_block)

let emit_function (graph : under_construction Ssa.graph) (cmm : Cmm.fundecl) :
    finished Ssa.graph * Ssa_selection.cmm_lets =
  let lets = { bindings = Instruction.Id.Tbl.create 16; bodies = [] } in
  let env =
    { graph;
      lets;
      vars = V.Map.empty;
      static_exceptions = Static_label.Map.empty;
      cold = false
    }
  in
  let env, _offset =
    List.fold_left
      (fun (env, offset) (id, ty) ->
        let n = Array.length ty in
        let projs =
          Array.init n (fun i -> Block.param (Ssa.entry graph) (offset + i))
        in
        env_add id projs env, offset + n)
      (env, 0) cmm.fun_args
  in
  let r = emit env (Cursor.start (Ssa.entry graph)) cmm.fun_body ~tail:true in
  assert (match r with Never_returns -> true | Ok _ -> false);
  let graph = Ssa.finish_graph graph in
  let cmm_lets = Instruction.Id.Tbl.create 16 in
  List.iter
    (fun body ->
      Instruction.Id.Tbl.replace cmm_lets
        (Instruction.Id.finished body)
        (Option.map
           (List.map Instruction.Id.finished)
           (Instruction.Id.Tbl.find lets.bindings body)))
    lets.bodies;
  graph, cmm_lets

let convert ~ppf_dump (cmm : Cmm.fundecl) ~keep_unused_ops :
    finished Ssa.graph * Ssa_selection.cmm_lets =
  try
    let function_info : Ssa.Function_info.t =
      { sym_name = cmm.fun_name.sym_name;
        parameters = cmm.fun_args;
        codegen_options = cmm.fun_codegen_options;
        dbg = cmm.fun_dbg;
        poll = cmm.fun_poll;
        ret_type = cmm.fun_ret_type
      }
    in
    let g = Ssa.create_graph function_info ~keep_unused_ops in
    emit_function g cmm
  with Misc.Fatal_error as exn ->
    let bt = Printexc.get_raw_backtrace () in
    Format.fprintf ppf_dump "*** Ssa_of_cmm error for %s: %s@.*** CMM:@.%a@."
      cmm.fun_name.sym_name (Printexc.to_string exn) Printcmm.fundecl cmm;
    Printexc.raise_with_backtrace exn bt
