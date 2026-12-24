(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

module Acc = Lcnf_acc
module G = Lcnf_globals
module E = Lcnf_env
module B = Lcnf_build
module Ty = Lcnf_types
module K = Flambda_kind
module KS = Flambda_kind.With_subkind
module RE = Flambda2_simplify.Rebuilt_expr

type callee =
  | Closure of Simple.t
  | Runtime_field of int

type call =
  { callee : callee;
    call_kind : Call_kind.t;
    args : Simple.t list;
    args_arity : [`Complex] Flambda_arity.t;
        (* The kinds with which the arguments are passed. An argument whose kind
           here is that of an integer of 8, 16 or 32 bits is a naked immediate
           in [args]. [create_apply] converts it (see
           [Lcnf_types.c_param_arity]). *)
    result : Lcnf.ty;
    narrow_result : bool
        (* Whether only the low bits of the result, as many as its type has, are
           meaningful. This is the case for a C function returning a small
           integer. *)
  }

type application =
  | Call of call
  | Closure_value of callee
  | Load_constant of
      { symbol : Symbol.t;
        ty : Lcnf.ty
      }
  | Inline_value of Lcnf.value
  | Force_constant of
      { index : int;
        force : call;
        ty : Lcnf.ty
      }
  | Failing_application of string
  | Unsupported_application of string

let closure_reference (env : E.t) name closure_symbol =
  let closure = Simple.symbol closure_symbol in
  match E.recursive_group env with
  | Some (names, coercion) when Lcnf.Name.Set.mem name names ->
    Simple.apply_coercion closure coercion
  | Some _ | None -> closure

let closure_call' ~callee args =
  { callee;
    call_kind = Call_kind.indirect_function_call_unknown_arity;
    args;
    args_arity =
      Flambda_arity.create_singletons (List.map (fun _ -> KS.any_value) args);
    result = Tobject;
    narrow_result = false
  }

let closure_call ~callee args = Call (closure_call' ~callee args)

(* A call to a function of another unit. Simplify turns it into a direct call
   when that unit's .cmx file is available. *)
let imported_call closure_symbol (decl : Lcnf.decl) args =
  Call
    { callee = Closure (Simple.symbol closure_symbol);
      call_kind = Call_kind.indirect_function_call_known_arity ~code_ids:Unknown;
      args = Ty.non_void_args decl.params args;
      args_arity = Ty.param_arity decl.params;
      result = decl.result;
      narrow_result = false
    }

let direct_call ~callee code_id (decl : Lcnf.decl) args =
  Call
    { callee = Closure callee;
      call_kind = Call_kind.direct_function_call code_id;
      args = Ty.non_void_args decl.params args;
      args_arity = Ty.param_arity decl.params;
      result = decl.result;
      narrow_result = false
    }

(* A call of the function that computes a closed term and returns a value of
   type [result]. The parameter of that function has type [Void], so no argument
   is passed. *)
let closed_term_call (env : E.t) name (ids : G.function_identifiers) ~result =
  { callee = Closure (closure_reference env name (G.closure_symbol ids));
    call_kind = Call_kind.direct_function_call (G.code_id ids);
    args = [];
    args_arity = Ty.closed_term_param_arity;
    result;
    narrow_result = false
  }

let force_call env name ids = closed_term_call env name ids ~result:Tobject

(* The call kind for C functions: through [caml_c_call], with arbitrary
   effects. *)
let c_call_kind =
  Call_kind.c_call ~needs_caml_c_call:true ~is_c_builtin:false
    ~effects:Arbitrary_effects ~coeffects:Has_coeffects ~fat_ptr_arg_starts:[]

(* A call to a C function. *)
let c_call symbol (decl : Lcnf.decl) args =
  let params, args = Ty.extern_params_and_args decl.params args in
  Call
    { callee = Closure (Simple.symbol symbol);
      call_kind = c_call_kind;
      args;
      args_arity = Ty.c_param_arity params;
      result = decl.result;
      narrow_result = true
    }

(* A call to a function of the Lean runtime that is implemented in OxCaml.
   Unboxed scalars are passed unboxed. A function none of whose parameters are
   passed takes a unit value instead. *)
let runtime_call t field (decl : Lcnf.decl) args =
  let args, args_arity =
    match Ty.extern_params_and_args decl.params args with
    | _, [] -> [G.tagged_int t 0], Flambda_arity.create_singletons [KS.any_value]
    | params, (_ :: _ as args) -> args, Ty.param_arity params
  in
  Call
    { callee = Runtime_field field;
      call_kind = Call_kind.indirect_function_call_known_arity ~code_ids:Unknown;
      args;
      args_arity;
      result = decl.result;
      narrow_result = false
    }

let runtime_c_call name args =
  { callee = Closure (Simple.symbol (Lcnf_names.external_symbol name));
    call_kind = c_call_kind;
    args;
    args_arity =
      Flambda_arity.create_singletons (List.map (fun _ -> KS.any_value) args);
    result = Tobject;
    narrow_result = false
  }

let runtime_helper_call t name args =
  let field = Lcnf_runtime.required_field (G.runtime t) name in
  closure_call' ~callee:(Runtime_field field) args

(* A closure that fails with [message] when it is called. *)
let failing_closure acc t message =
  Call
    (runtime_helper_call t "oxcaml_missing_extern_closure"
       [Simple.symbol (Acc.string_symbol acc message)])

let site (env : E.t) =
  match E.decl env with
  | None -> "in the initialisation of the module"
  | Some decl -> (
    match decl.loc with
    | None -> Format.asprintf "in %a" Lcnf.Name.print decl.name
    | Some loc ->
      Format.asprintf "in %a (%s:%d)" Lcnf.Name.print decl.name
        loc.loc_start.pos_fname loc.loc_start.pos_lnum)

let record_unsupported acc (env : E.t) reason =
  let loc = Option.bind (E.decl env) (fun (decl : Lcnf.decl) -> decl.loc) in
  Acc.record_unsupported acc ~loc (site env ^ ": " ^ reason);
  Printf.sprintf "Unsupported LCNF code %s: %s" (site env) reason

let stubbed = "; it was compiled with -lean-stub-missing-externs"

(* Returns the message with which a use of [name] fails. [name] is the function
   [c_name] of Lean's runtime, which the OxCaml runtime lacks. Without the
   option, only a unit of Lean's libraries contains this message. If [reported],
   the use is also recorded as unsupported, for the reason for which the unit is
   rejected without the option. *)
let missing_extern acc t env name ~c_name ~reported =
  if reported
  then
    ignore
      (record_unsupported acc env
         (Format.asprintf "%a %s" Lcnf.Name.print name
            (G.missing_primitive c_name))
        : string);
  Printf.sprintf "%s, used %s, is not implemented in the OxCaml Lean runtime%s"
    c_name (site env)
    (if G.stub_missing_externs t then stubbed else "")

let missing_declaration_message env name =
  Format.asprintf "%a, used %s, has no code because Lean provided none%s"
    Lcnf.Name.print name (site env) stubbed

let unsupported_global name reason =
  Unsupported_application (Format.asprintf "%a %s" Lcnf.Name.print name reason)

let full_application acc t env name args =
  let args = E.simples_of_args acc env args in
  let global = G.find_global t name in
  (match G.decl global with
  | Some decl when List.compare_lengths args decl.params <> 0 ->
    Misc.fatal_errorf
      "Lcnf_calls: %a applied to %d arguments (Lcnf.read_file checks arities)"
      Lcnf.Name.print name (List.length args)
  | Some _ | None -> ());
  match global with
  | Function { decl; ids } ->
    let callee = closure_reference env name (G.closure_symbol ids) in
    direct_call ~callee (G.code_id ids) decl args
  | Constant { decl; symbol } -> Load_constant { symbol; ty = decl.result }
  | Inlined_constant { value; decl = _ } -> Inline_value value
  | Lazy_constant { decl; index; ids } ->
    Force_constant { index; force = force_call env name ids; ty = decl.result }
  | Recomputed_constant { decl; ids } ->
    Call (closed_term_call env name ids ~result:decl.result)
  | Imported { decl; closure_symbol } -> imported_call closure_symbol decl args
  | Runtime { decl; field } -> runtime_call t field decl args
  | External { decl; symbol } -> c_call symbol decl args
  | Missing_extern { c_name; reported; decl = _ } ->
    Failing_application (missing_extern acc t env name ~c_name ~reported)
  | Missing_declaration ->
    Failing_application (missing_declaration_message env name)
  | Unsupported_global reason -> unsupported_global name reason

let partial_application acc t env name args =
  let apply callee =
    match args with
    | [] -> Closure_value callee
    | _ :: _ -> closure_call ~callee (E.simples_of_args acc env args)
  in
  match G.find_global t name with
  | Function { ids; decl = _ } ->
    apply (Closure (closure_reference env name (G.closure_symbol ids)))
  | Imported { decl; closure_symbol } when Lcnf.is_boxed_only decl ->
    apply (Closure (Simple.symbol closure_symbol))
  | Runtime { decl; field } when Ty.is_closure_compatible decl ->
    apply (Runtime_field field)
  (* A closure that fails when it is called, so the arguments are dropped. *)
  | Missing_extern { c_name; reported; decl = _ } ->
    failing_closure acc t (missing_extern acc t env name ~c_name ~reported)
  | Missing_declaration ->
    failing_closure acc t (missing_declaration_message env name)
  | Unsupported_global reason -> unsupported_global name reason
  | Imported _ | Runtime _ | Constant _ | Inlined_constant _ | Lazy_constant _
  | Recomputed_constant _ | External _ ->
    Unsupported_application
      (Format.asprintf "partial application of %a" Lcnf.Name.print name)

let closure_application acc env closure args =
  closure_call
    ~callee:(Closure (E.simple_of_var env closure))
    (E.simples_of_args acc env args)

let bind_callee acc t env callee ~body =
  match callee with
  | Closure closure -> body closure
  | Runtime_field field ->
    Acc.record_runtime_use acc;
    B.bind_prim t env "runtime"
      (B.block_load t ~field (Simple.symbol (Lcnf_runtime.symbol ())))
      ~body

(* Binds the arguments of a call with the kinds of [args_arity]. An argument
   whose kind there is that of an integer of 8, 16 or 32 bits is a naked
   immediate, and is converted to that kind. The conversion keeps the low bits
   of the argument, which are the only bits that are passed. *)
let bind_args t env args args_arity ~body =
  let narrow_integer kind : K.Standard_int_or_float.t option =
    match KS.kind kind with
    | Naked_number Naked_int8 -> Some Naked_int8
    | Naked_number Naked_int16 -> Some Naked_int16
    | Naked_number Naked_int32 -> Some Naked_int32
    | Value | Region | Rec_info
    | Naked_number
        ( Naked_immediate | Naked_int64 | Naked_nativeint | Naked_float
        | Naked_float32 | Naked_vec128 | Naked_vec256 | Naked_vec512
        | Naked_mask ) ->
      None
  in
  let rec bind rev_args args kinds =
    match args, kinds with
    | [], [] -> body (List.rev rev_args)
    | arg :: args, kind :: kinds -> (
      match narrow_integer kind with
      | None -> bind (arg :: rev_args) args kinds
      | Some dst ->
        B.bind_prim t env "narrow_arg"
          (Unary (Num_conv { src = Naked_immediate; dst }, arg))
          ~body:(fun arg -> bind (arg :: rev_args) args kinds))
    | [], _ :: _ | _ :: _, [] ->
      Misc.fatal_errorf "Lcnf_calls: %d arguments for the arity %a"
        (List.length args + List.length rev_args)
        Flambda_arity.print args_arity
  in
  bind [] args (Flambda_arity.unarize args_arity)

let create_apply acc t (env : E.t)
    { callee; call_kind; args; args_arity; result; narrow_result } ~continuation
    =
  let apply ~continuation =
    bind_callee acc t env callee ~body:(fun callee ->
        bind_args t env args args_arity ~body:(fun args ->
            let apply =
              Flambda.Apply.create ~callee:(Some callee)
                ~continuation:(Return continuation) (E.exn_continuation env)
                ~args ~args_arity ~return_arity:(Ty.result_arity result)
                ~call_kind
                ~return_mode:
                  (Alloc_mode.For_applications.not_alloc_stack
                     ~alloc_region:(E.alloc_region env))
                (E.dbg env) ~callsite_counter:None ~inlined:Default_inlined
                ~inlining_state:(Inlining_state.default ~round:0)
                ~probe:None ~position:Normal ~yielding:May_yield
                ~relative_history:Inlining_history.Relative.empty
            in
            RE.create_apply B.are_rebuilding ~is_cold:false apply))
  in
  match if narrow_result then Ty.narrow_mask result else None with
  | None -> apply ~continuation
  | Some mask ->
    let wide_cont = Continuation.create ~name:"wide" () in
    let wide, param = B.fresh_param "wide" (Ty.kind_of_ty result) in
    let mask =
      Simple.const (Reg_width_const.naked_immediate (G.target_int t mask))
    in
    B.let_cont wide_cont [param]
      ~handler:
        (B.bind_prim t env "narrow"
           (Binary (Int_arith (Naked_immediate, And), Simple.var wide, mask))
           ~body:(fun narrow -> B.apply_cont env continuation [narrow]))
      ~body:(apply ~continuation:wide_cont)

let bind_call acc t env name (call : call) ~(body : Simple.t -> RE.t) =
  let cont = Continuation.create ~name () in
  let var, param = B.fresh_param name (Ty.kind_of_ty call.result) in
  B.let_cont cont [param]
    ~handler:(body (Simple.var var))
    ~body:(create_apply acc t env call ~continuation:cont)

let bind_literal acc t env name (lit : Lcnf.lit) ~body =
  match B.literal acc t lit, lit with
  | Some simple, _ -> body simple
  | None, Nat digits ->
    bind_call acc t env name
      (runtime_helper_call t "oxcaml_cstr_to_nat"
         [Simple.symbol (Acc.string_symbol acc digits)])
      ~body
  | None, Bytes contents ->
    (* A new array each time, made from a string with the same bytes. *)
    bind_call acc t env name
      (runtime_helper_call t "lean_string_to_utf8"
         [Simple.symbol (Acc.string_symbol acc contents)])
      ~body
  | None, (Str _ | U8 _ | U16 _ | U32 _ | U64 _ | Usize_lit _ | F64 _ | F32 _)
    ->
    Misc.fatal_errorf
      "Lcnf_calls: Lcnf_build.literal gives a constant for every literal of \
       this type"

(* Binds the boxed value of a closed term that is computed when first used. The
   value is read from the term's element of the unit's array. If that element is
   still the block that marks an uncomputed term, [force] computes the value.
   Several domains may find the element unset and compute the value. Only the
   first to finish stores its result, and [force] returns that stored value to
   all of them. The element is written once, atomically, so a read returns
   either the marker block or the value. *)
let bind_forced acc t env name ~index (force : call) ~(body : Simple.t -> RE.t)
    =
  let unit = G.compilation_unit t in
  let forced = Continuation.create ~name:"forced" () in
  let compute = Continuation.create ~name:"compute" () in
  let var, param = B.fresh_param name KS.any_value in
  let arm cont args =
    Switch_arm.from_apply_cont
      (Flambda.Apply_cont.create cont ~args ~dbg:(E.dbg env))
  in
  let switch cached is_unset =
    let arms =
      Target_ocaml_int.Map.of_list
        [G.target_int t 0, arm forced [cached]; G.target_int t 1, arm compute []]
    in
    RE.create_switch B.are_rebuilding ~is_cold:false
      (Flambda.Switch.create ~condition_dbg:(E.dbg env) ~scrutinee:is_unset
         ~arms)
  in
  let lookup =
    B.bind_prim t env "closed_terms"
      (B.block_load t ~field:0 (Simple.symbol (Lcnf_names.cells_symbol unit)))
      ~body:(fun cells ->
        B.bind_prim t env "cached" (B.cell_load t ~index cells)
          ~body:(fun cached ->
            B.bind_prim t env "is_unset"
              (Binary
                 ( Phys_equal Eq,
                   cached,
                   Simple.symbol (Lcnf_names.unset_symbol unit) ))
              ~body:(switch cached)))
  in
  B.let_cont forced [param]
    ~handler:(body (Simple.var var))
    ~body:
      (B.let_cont compute []
         ~handler:(create_apply acc t env force ~continuation:forced)
         ~body:lookup)

(* [Invalid] cannot be used here, since it states that the code is never
   reached, and Simplify removes the branches leading to it. A function of the
   runtime is called instead. That function does not return, but it is called as
   one that does, so that nothing is deduced from the call. In particular, the
   definitions that follow the call at toplevel are kept. *)
let fail_then acc t env message ~(after : RE.t) =
  bind_call acc t env "failed"
    (runtime_helper_call t "oxcaml_missing_extern"
       [Simple.symbol (Acc.string_symbol acc message)])
    ~body:(fun (_ : Simple.t) -> after)

let fail acc t (env : E.t) message =
  fail_then acc t env message
    ~after:
      (B.apply_cont env
         (E.return_continuation env)
         [B.zero_of_ty t (E.return_ty env)])

let unsupported acc t env fmt =
  Format.kasprintf
    (fun reason -> fail acc t env (record_unsupported acc env reason))
    fmt

let unsupported_then acc t env ~after fmt =
  Format.kasprintf
    (fun reason ->
      fail_then acc t env (record_unsupported acc env reason) ~after)
    fmt
