(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Vincent Laviron, OCamlPro                        *)
(*                                                                        *)
(*   Copyright 2017 OCamlPro SAS                                          *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-40-41-42"]

open! Int_replace_polymorphic_compare
module V = Backend_var
module VP = Backend_var.With_provenance

(* Check a number of continuation-related invariants *)

module Env : sig
  type t

  val init : unit -> t

  val handler : t -> cont:Static_label.t -> arg_num:int -> t

  val jump : t -> exit_label:Cmm.exit_label -> arg_num:int -> unit

  val report : Format.formatter -> bool
end = struct
  type t = {
    bound_handlers : int Static_label.Map.t;
  }

  type error =
    | Unbound_handler of { cont: Static_label.t }
    | Multiple_handlers of { cont: Static_label.t; }
    | Wrong_arguments_number of
        { cont: Static_label.t; handler_args: int; jump_args: int; }

  module Error = struct
    type t = error

    let compare = Stdlib.compare
  end

  module ErrorSet = Set.Make(Error)

  type persistent_state = {
    mutable all_handlers : Static_label.Set.t;
    mutable errors : ErrorSet.t;
  }

  let state = {
    all_handlers = Static_label.Set.empty;
    errors = ErrorSet.empty;
  }

  let record_error error =
    state.errors <- ErrorSet.add error state.errors

  let unbound_handler cont =
    record_error (Unbound_handler { cont; })

  let multiple_handler cont =
    record_error (Multiple_handlers { cont; })

  let wrong_arguments cont handler_args jump_args =
    record_error (Wrong_arguments_number { cont; handler_args; jump_args; })

  let init () =
    state.all_handlers <- Static_label.Set.empty;
    state.errors <- ErrorSet.empty;
    {
      bound_handlers = Static_label.Map.empty;
    }

  let handler t ~cont ~arg_num =
    if Static_label.Set.mem cont state.all_handlers then multiple_handler cont;
    state.all_handlers <- Static_label.Set.add cont state.all_handlers;
    let bound_handlers = Static_label.Map.add cont arg_num t.bound_handlers in
    { bound_handlers; }

  let jump t ~exit_label ~arg_num =
    match (exit_label : Cmm.exit_label) with
    | Return_lbl -> ()
    | Lbl cont ->
      match Static_label.Map.find cont t.bound_handlers with
      | handler_args ->
        if arg_num <> handler_args then
          wrong_arguments cont handler_args arg_num
      | exception Not_found -> unbound_handler cont

  let print_error ppf error =
    match error with
    | Unbound_handler { cont } ->
      if Static_label.Set.mem cont state.all_handlers then
        Format.fprintf ppf
          "Continuation %a was used outside the scope of its handler"
          Static_label.format cont
      else
        Format.fprintf ppf
          "Continuation %a was used but never bound"
          Static_label.format cont
    | Multiple_handlers { cont; } ->
      Format.fprintf ppf
        "Continuation %a was declared in more than one handler"
        Static_label.format cont
    | Wrong_arguments_number { cont; handler_args; jump_args } ->
      Format.fprintf ppf
        "Continuation %a was declared with %d arguments but called with %d"
        Static_label.format cont
        handler_args
        jump_args

  let print_error_newline ppf error =
    Format.fprintf ppf "%a@." print_error error

  let report ppf =
    if ErrorSet.is_empty state.errors then false
    else begin
      ErrorSet.iter (fun err -> print_error_newline ppf err) state.errors;
      true
    end
end

let rec check env (expr : Cmm.expression) =
  match expr with
  | Cconst_int _ | Cconst_natint _ | Cconst_float32 _ | Cconst_float _
  | Cconst_symbol _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
  | Cconst_mask _ | Cvar _ | Cinvalid _ ->
    ()
  | Clet (_, expr, body) ->
    check env expr;
    check env body
  | Cphantom_let (_, _, expr) ->
    check env expr
  | Cname_for_debugger (_, expr) ->
    check env expr
  | Ctuple exprs ->
    List.iter (check env) exprs
  | Cop (_, args, _) ->
    List.iter (check env) args;
  | Csequence (expr1, expr2) ->
    check env expr1;
    check env expr2
  | Cifthenelse (test, _, _, ifso, _, _, ifnot, _) ->
    check env test;
    check env ifso;
    check env ifnot
  | Cswitch (body, _, branches, _) ->
    check env body;
    Array.iter (fun (expr, _, _) -> check env expr) branches
  | Ccatch (flag, handlers, body) ->
    let env_extended =
      List.fold_left
        (fun env Cmm.{label = cont; params = args; _} ->
           Env.handler env ~cont:cont ~arg_num:(List.length args))
        env
        handlers
    in
    check env_extended body;
    let env_handler =
      match flag with
      | Recursive -> env_extended
      | Normal | Exn_handler -> env
    in
    List.iter (fun Cmm.{body = handler; _} -> check env_handler handler) handlers
  | Cexit (exit_label, args, _trap_actions) ->
    Env.jump env ~exit_label ~arg_num:(List.length args)

let run ppf (fundecl : Cmm.fundecl) =
  let env = Env.init () in
  check env fundecl.fun_body;
  Env.report ppf

(* Machtype checking *)

let machtype_of_float_width : Cmm.float_width -> Cmm.machtype = function
  | Float64 -> Cmm.typ_float
  | Float32 -> Cmm.typ_float32

let machtype_of_vector_width : Cmm.vector_width -> Cmm.machtype = function
  | Vec128 -> Cmm.typ_vec128
  | Vec256 -> Cmm.typ_vec256
  | Vec512 -> Cmm.typ_vec512

let machtype_of_vec128_scalar : Cmm.vec128_type -> Cmm.machtype = function
  | Float64x2 -> Cmm.typ_float
  | Float32x4 -> Cmm.typ_float32
  | Float16x8 -> Misc.fatal_error "float16x8: scalar type not supported"
  | Int8x16 | Int16x8 | Int32x4 | Int64x2 -> Cmm.typ_int

let machtype_of_vec256_scalar : Cmm.vec256_type -> Cmm.machtype = function
  | Float64x4 -> Cmm.typ_float
  | Float32x8 -> Cmm.typ_float32
  | Float16x16 -> Misc.fatal_error "float16x16: scalar type not supported"
  | Int8x32 | Int16x16 | Int32x8 | Int64x4 -> Cmm.typ_int

let machtype_of_vec512_scalar : Cmm.vec512_type -> Cmm.machtype = function
  | Float64x8 -> Cmm.typ_float
  | Float32x16 -> Cmm.typ_float32
  | Float16x32 -> Misc.fatal_error "float16x32: scalar type not supported"
  | Int8x64 | Int16x32 | Int32x16 | Int64x8 -> Cmm.typ_int

let machtype_of_atomic_bitwidth : Cmm.atomic_bitwidth -> Cmm.machtype = function
  | Thirtytwo | Sixtyfour | Word_int -> Cmm.typ_int
  | Word_val -> Cmm.typ_val

let reinterpret_cast_arg_type : Cmm.reinterpret_cast -> Cmm.machtype = function
  | Int64_of_value -> Cmm.typ_val
  | Int64_of_pointer -> Cmm.typ_out_of_heap_data_pointer
  | Value_of_int64 -> Cmm.typ_int
  | Float_of_float32 -> Cmm.typ_float32
  | Float32_of_float -> Cmm.typ_float
  | Float_of_int64 -> Cmm.typ_int
  | Int64_of_float -> Cmm.typ_float
  | Float32_of_int32 -> Cmm.typ_int
  | Int32_of_float32 -> Cmm.typ_float32
  | Mask_of_int64 -> Cmm.typ_int
  | Int64_of_mask -> Cmm.typ_mask
  | V128_of_vec width | V256_of_vec width | V512_of_vec width ->
    machtype_of_vector_width width

let static_cast_arg_type : Cmm.static_cast -> Cmm.machtype = function
  | Float_of_int64 _ -> Cmm.typ_int
  | Int64_of_float width -> machtype_of_float_width width
  | Float_of_float32 -> Cmm.typ_float32
  | Float32_of_float -> Cmm.typ_float
  | V128_of_scalar ty -> machtype_of_vec128_scalar ty
  | Scalar_of_v128 _ -> Cmm.typ_vec128
  | V256_of_scalar ty -> machtype_of_vec256_scalar ty
  | Scalar_of_v256 _ -> Cmm.typ_vec256
  | V512_of_scalar ty -> machtype_of_vec512_scalar ty
  | Scalar_of_v512 _ -> Cmm.typ_vec512

type expected_arg_type =
  | Exactly of Cmm.machtype
  | One_of of Cmm.machtype list
  | Any_machtype
      (** For argument slots whose machtype is not determined by the operation,
          e.g. arguments to an application whose signature is not known. *)

type expected_arg_types =
  | Args of expected_arg_type list
      (** Exactly as many arguments as listed, checked slotwise. *)
  | Any_number_of of expected_arg_type
      (** Any number of arguments, each checked against the given
          constraint. *)
  | Args_then_any_number_of of expected_arg_type list * expected_arg_type
      (** At least the listed arguments, checked slotwise, followed by any
          number of arguments checked against the second constraint. *)

(* The machtypes an operation expects for its arguments *)
let oper_arg_types : Cmm.operation -> expected_arg_types = function
  | Capply _ ->
    Args_then_any_number_of
      ([Exactly Cmm.typ_code_pointer], Any_machtype)
  | Cextcall { ty_args = []; _ } ->
    (* An empty [ty_args] means "all arguments are machine words". *)
    Any_number_of (Exactly Cmm.typ_addr)
  | Cextcall { ty_args = (_ :: _) as ty_args; _ } ->
    Args
      (List.concat_map
         (fun (ty_arg : Cmm.exttype) ->
           match ty_arg with
           | XInt -> [One_of [Cmm.typ_val; Cmm.typ_code_pointer]]
           | XInt8 | XInt16 | XInt32 | XInt64 | XMask | XFloat32 | XFloat
           | XVec128 | XVec256 | XVec512 ->
             [Exactly (Cmm.machtype_of_exttype ty_arg)]
           | XDummy_int | XDummy_float -> [Exactly Cmm.typ_void]
           | XFat_pointer -> [Exactly Cmm.typ_val; Exactly Cmm.typ_int])
         ty_args)
  | Cload _ -> Args [Exactly Cmm.typ_addr]
  | Calloc (_, kind) ->
    let machtype_for_all_fields =
      match kind with
      | Alloc_block_kind_other ->
        (* Mixed blocks are also allocated with this kind: fields after the
           scannable prefix may be unboxed, and the prefix length is only
           encoded in the header argument. *)
        Any_machtype
      | Alloc_block_kind_float | Alloc_block_kind_float_array ->
        Exactly Cmm.typ_float
      | Alloc_block_kind_int_u_array | Alloc_block_kind_int64_u_array ->
        Exactly Cmm.typ_int
      | Alloc_block_kind_mask | Alloc_block_kind_mask_u_array ->
        Exactly Cmm.typ_mask
      | Alloc_block_kind_vec128_u_array -> Exactly Cmm.typ_vec128
      | Alloc_block_kind_vec256_u_array -> Exactly Cmm.typ_vec256
      | Alloc_block_kind_vec512_u_array -> Exactly Cmm.typ_vec512
      | Alloc_block_kind_closure | Alloc_block_kind_boxed_int _
      | Alloc_block_kind_float32 | Alloc_block_kind_vec128
      | Alloc_block_kind_vec256 | Alloc_block_kind_vec512
      | Alloc_block_kind_float32_u_array | Alloc_block_kind_int8_u_array
      | Alloc_block_kind_int16_u_array | Alloc_block_kind_int32_u_array ->
        (* Closures and custom blocks mix code pointers, raw words and
           payloads; packed u-arrays mix packed words with a raw last
           element. *)
        Any_machtype
    in
    Args_then_any_number_of
      ([Exactly Cmm.typ_int (* header *)], machtype_for_all_fields)
  | Cstore (memory_chunk, _) ->
    Args
      [ Exactly Cmm.typ_addr;
        Exactly (Cmm.machtype_of_memory_chunk memory_chunk) ]
  | Cand | Ccmpi (Ceq | Cne) ->
    Args [Exactly Cmm.typ_val; Exactly Cmm.typ_val]
  | Csubi | Cor | Cxor
  | Ccmpi (Clt | Cgt | Cle | Cge | Cult | Cugt | Cule | Cuge) ->
    Args [Exactly Cmm.typ_int; Exactly Cmm.typ_int]
  | Cnot -> Args [Exactly Cmm.typ_int]
  | Caddi | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Cmuli64 _ ->
    Args [Exactly Cmm.typ_int; Exactly Cmm.typ_int]
  | Clsl | Clsr | Casr ->
    Args [Exactly Cmm.typ_int; Exactly Cmm.typ_int]
  | Cclz | Cctz | Cpopcnt | Cbswap _ -> Args [Exactly Cmm.typ_int]
  | Caddi128 | Csubi128 ->
    Args
      [ Exactly Cmm.typ_int; Exactly Cmm.typ_int;
        Exactly Cmm.typ_int; Exactly Cmm.typ_int ]
  | Ccsel ty -> Args [Exactly Cmm.typ_int; Exactly ty; Exactly ty]
  | Cprefetch _ -> Args [Exactly Cmm.typ_addr]
  | Catomic { op = Fetch_and_add | Add | Sub | Land | Lor | Lxor; _ } ->
    Args [Exactly Cmm.typ_int; Exactly Cmm.typ_addr]
  | Catomic { op = Exchange; size } ->
    Args [Exactly (machtype_of_atomic_bitwidth size); Exactly Cmm.typ_addr]
  | Catomic { op = Compare_set | Compare_exchange; size } ->
    let ty = machtype_of_atomic_bitwidth size in
    Args [Exactly ty; Exactly ty; Exactly Cmm.typ_addr]
  | Caddv -> Args [Exactly Cmm.typ_val; Exactly Cmm.typ_int]
  | Cadda -> Args [Exactly Cmm.typ_addr; Exactly Cmm.typ_int]
  | Cadd_pointer ->
    Args [Exactly Cmm.typ_out_of_heap_data_pointer; Exactly Cmm.typ_int]
  | Cnegf width | Cabsf width -> Args [Exactly (machtype_of_float_width width)]
  | Caddf width | Csubf width | Cmulf width | Cdivf width ->
    let ty = machtype_of_float_width width in
    Args [Exactly ty; Exactly ty]
  | Cpackf32 ->
    (* Two float32s held in the low bits of float registers. *)
    Args [Exactly Cmm.typ_float; Exactly Cmm.typ_float]
  | Ccmpf (width, _) ->
    let ty = machtype_of_float_width width in
    Args [Exactly ty; Exactly ty]
  | Creinterpret_cast cast -> Args [Exactly (reinterpret_cast_arg_type cast)]
  | Cstatic_cast cast -> Args [Exactly (static_cast_arg_type cast)]
  | Craise _ ->
    (* The exception, followed by the extra args of the innermost exception
       handler on the trap stack, whose machtypes are not known here. *)
    Args_then_any_number_of ([Exactly Cmm.typ_val], Any_machtype)
  | Cprobe _ -> Any_number_of Any_machtype
  | Copaque ty -> Args [Exactly ty]
  | Cprobe_is_enabled _ | Cbeginregion | Cdls_get | Ctls_get | Cdomain_index
  | Cpoll | Cpause | Cthread_self_id ->
    Args []
  | Cendregion -> Args [Exactly Cmm.typ_int]
  | Ctuple_field (_, fields_ty) ->
    Args [Exactly (Array.concat (Array.to_list fields_ty))]

type inferred_machtype =
  | Machtype of Cmm.machtype
  | Never_returns

let print_inferred_machtype ppf = function
  | Machtype ty -> Printcmm.machtype ppf ty
  | Never_returns -> Format.pp_print_string ppf "never_returns"

let dbg_suffix dbg =
  if Debuginfo.is_none dbg
  then ""
  else Format.asprintf " at %a" Debuginfo.print_compact dbg

let is_machtype_compatible ~(expected : Cmm.machtype) (actual : Cmm.machtype) =
  Array.length expected = Array.length actual
  && Array.for_all2
       (fun expected_comp actual_comp ->
          Cmm.ge_component_bool expected_comp actual_comp
          ||
          (* [Int], [Val], and [Static_block] are treated as compatible. See
             the doc comment for [check_machtypes]. *)
          ( ( Cmm.equal_machtype_component expected_comp Int
              || Cmm.equal_machtype_component expected_comp Static_block )
            &&
            ( Cmm.equal_machtype_component actual_comp Int
              || Cmm.equal_machtype_component actual_comp Val
              || Cmm.equal_machtype_component actual_comp Static_block ) ))
       expected actual

(* [what] is only evaluated on error. *)
let check_machtype ~dbg ~(what : unit -> string) ~(expected : Cmm.machtype)
      (actual : inferred_machtype) =
  match actual with
  | Never_returns -> ()
  | Machtype actual ->
    if not (is_machtype_compatible ~expected actual)
    then
      Misc.fatal_errorf
        "Cmm machtype check failed%s:\n  %s has machtype %a but %a was expected"
        (dbg_suffix dbg) (what ()) Printcmm.machtype actual Printcmm.machtype
        expected

let check_machtype_one_of ~dbg ~(what : unit -> string)
      ~(expected : Cmm.machtype list) (actual : inferred_machtype) =
  match actual with
  | Never_returns -> ()
  | Machtype actual ->
    if
      not
        (List.exists
           (fun expected -> is_machtype_compatible ~expected actual)
           expected)
    then
      Misc.fatal_errorf
        "Cmm machtype check failed%s:\n  %s has machtype %a but one of [%a] \
         was expected"
        (dbg_suffix dbg) (what ()) Printcmm.machtype actual
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf "; ")
           Printcmm.machtype)
        expected

let join_inferred_machtypes ~dbg ty1 ty2 : inferred_machtype =
  match ty1, ty2 with
  | Never_returns, ty | ty, Never_returns -> ty
  | Machtype ty1, Machtype ty2 ->
    if Array.length ty1 <> Array.length ty2
    then
      Misc.fatal_errorf
        "Cmm machtype check failed%s: join of machtype %a and machtype %a, \
         which do not have the same number of components"
        (dbg_suffix dbg) Printcmm.machtype ty1 Printcmm.machtype ty2
    else
      match
        Misc.Stdlib.Array.all_somes (Array.map2 Cmm.lub_component_opt ty1 ty2)
      with
      | Some lub -> Machtype lub
      | None ->
        Misc.fatal_errorf
          "Cmm machtype check failed%s: join of incomparable machtype %a and \
           machtype %a"
          (dbg_suffix dbg) Printcmm.machtype ty1 Printcmm.machtype ty2

let join_inferred_machtype_list ~dbg tys : inferred_machtype =
  List.fold_left (join_inferred_machtypes ~dbg) Never_returns tys

type typechecking_env =
  { vars : Cmm.machtype V.Map.t;
    handlers : Cmm.machtype list Static_label.Map.t;
    return_type : Cmm.machtype
  }

let concat_inferred_machtypes tys : inferred_machtype =
  let rec collect rev_tys = function
    | [] -> Machtype (Array.concat (List.rev rev_tys))
    | Never_returns :: _ -> Never_returns
    | Machtype ty :: tys -> collect (ty :: rev_tys) tys
  in
  collect [] tys

let rec infer_machtype env (expr : Cmm.expression) : inferred_machtype =
  match expr with
  | Cconst_int _ | Cconst_natint _ -> Machtype Cmm.typ_int
  | Cconst_symbol (sym, _) -> Machtype sym.sym_type
  | Cconst_float _ -> Machtype Cmm.typ_float
  | Cconst_float32 _ -> Machtype Cmm.typ_float32
  | Cconst_vec128 _ -> Machtype Cmm.typ_vec128
  | Cconst_vec256 _ -> Machtype Cmm.typ_vec256
  | Cconst_vec512 _ -> Machtype Cmm.typ_vec512
  | Cconst_mask _ -> Machtype Cmm.typ_mask
  | Cvar var -> (
    match V.Map.find_opt var env.vars with
    | Some ty -> Machtype ty
    | None ->
      Misc.fatal_errorf "Cmm machtype check failed: unbound variable %a"
        V.print var)
  | Clet (var, defining_expr, body) -> (
    match infer_machtype env defining_expr with
    | Never_returns -> Never_returns
    | Machtype ty ->
      infer_machtype
        { env with vars = V.Map.add (VP.var var) ty env.vars }
        body)
  | Cphantom_let (_, _, body) | Cname_for_debugger (_, body) ->
    infer_machtype env body
  | Ctuple exprs ->
    concat_inferred_machtypes (List.map (infer_machtype env) exprs)
  | Cop (op, args, dbg) -> typecheck_cop env op args dbg
  | Csequence (expr1, expr2) -> (
    match infer_machtype env expr1 with
    | Never_returns -> Never_returns
    | Machtype _ -> infer_machtype env expr2)
  | Cifthenelse (cond, _, _, ifso, _, _, ifnot, dbg) -> (
    let cond_ty = infer_machtype env cond in
    check_machtype ~dbg
      ~what:(fun () -> "if-then-else condition")
      ~expected:Cmm.typ_int cond_ty;
    match cond_ty with
    | Never_returns -> Never_returns
    | Machtype _ ->
      join_inferred_machtypes ~dbg (infer_machtype env ifso)
        (infer_machtype env ifnot))
  | Cswitch (scrutinee, _, cases, dbg) -> (
    let scrutinee_ty = infer_machtype env scrutinee in
    check_machtype ~dbg
      ~what:(fun () -> "switch scrutinee")
      ~expected:Cmm.typ_int scrutinee_ty;
    match scrutinee_ty with
    | Never_returns -> Never_returns
    | Machtype _ ->
      join_inferred_machtype_list ~dbg
        (Array.to_list
           (Array.map
              (fun (case, _, _) -> infer_machtype env case)
              cases)))
  | Ccatch (_, handlers, body) ->
    let env =
      { env with
        handlers =
          List.fold_left
            (fun handlers (handler : Cmm.static_handler) ->
              Static_label.Map.add handler.label
                (List.map snd handler.params)
                handlers)
            env.handlers handlers
      }
    in
    let body_ty = infer_machtype env body in
    let handler_tys =
      List.map
        (fun (handler : Cmm.static_handler) ->
          let env =
            { env with
              vars =
                List.fold_left
                  (fun vars (var, ty) -> V.Map.add (VP.var var) ty vars)
                  env.vars handler.params
            }
          in
          infer_machtype env handler.body)
        handlers
    in
    join_inferred_machtype_list ~dbg:Debuginfo.none (body_ty :: handler_tys)
  | Cexit (label, args, _) ->
    (* Compare exit arguments and handler parameters after flattening their
       machtypes into components. *)
    let args_ty =
      concat_inferred_machtypes (List.map (infer_machtype env) args)
    in
    (match label with
    | Return_lbl ->
      check_machtype ~dbg:Debuginfo.none
        ~what:(fun () -> "return")
        ~expected:env.return_type args_ty
    | Lbl label -> (
      match Static_label.Map.find_opt label env.handlers with
      | None ->
        (* Exits to out-of-scope handlers are reported during selection. *)
        ()
      | Some param_tys ->
        check_machtype ~dbg:Debuginfo.none
          ~expected:(Array.concat param_tys)
          args_ty
          ~what:(fun () ->
            Format.asprintf "arguments of exit to %a" Static_label.format
              label)));
    Never_returns
  | Cinvalid _ -> Never_returns

and typecheck_cop env (op : Cmm.operation) (args : Cmm.expression list) dbg
    : inferred_machtype =
  let arg_tys = List.map (infer_machtype env) args in
  let check_arg arg_index expected actual =
    let what () =
      Format.asprintf
        "operation: %s\n  argument machtypes: [%a]\n  argument %d"
        (Printcmm.operation dbg op)
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf "; ")
           print_inferred_machtype)
        arg_tys (arg_index + 1)
    in
    match expected with
    | Any_machtype -> ()
    | Exactly expected -> check_machtype ~dbg ~expected actual ~what
    | One_of expected -> check_machtype_one_of ~dbg ~expected actual ~what
  in
  let arity_error expected_arity =
    Misc.fatal_errorf
      "Cmm machtype check failed at %a: operation %s expects %s arguments but \
       is given %d"
      Debuginfo.print_compact dbg
      (Printcmm.operation dbg op)
      expected_arity (List.length args)
  in
  (match oper_arg_types op with
  | Args expected_tys ->
    if List.compare_lengths expected_tys args <> 0
    then arity_error (string_of_int (List.length expected_tys));
    List.iteri
      (fun arg_index (expected, actual) -> check_arg arg_index expected actual)
      (List.combine expected_tys arg_tys)
  | Any_number_of expected ->
    List.iteri (fun arg_index actual -> check_arg arg_index expected actual)
      arg_tys
  | Args_then_any_number_of (expected_prefix, expected_rest) ->
    if List.compare_lengths expected_prefix args > 0
    then
      arity_error
        (Printf.sprintf "at least %d" (List.length expected_prefix));
    List.iteri
      (fun arg_index actual ->
        let expected =
          match List.nth_opt expected_prefix arg_index with
          | Some expected -> expected
          | None -> expected_rest
        in
        check_arg arg_index expected actual)
      arg_tys);
  if
    List.exists
      (function Never_returns -> true | Machtype _ -> false)
      arg_tys
  then Never_returns
  else
    match op with
    | Craise _
    | Cextcall { returns = false; _ }
    | Capply { returns = false; _ } ->
      Never_returns
    | Cextcall { returns = true; _ }
    | Capply { returns = true; _ }
    | Cload _ | Calloc _ | Cstore _ | Caddi | Csubi | Cmuli
    | Cmulhi _ | Cdivi _ | Cmodi _ | Caddi128 | Csubi128 | Cmuli64 _ | Cand
    | Cor | Cxor | Cnot | Clsl | Clsr | Casr | Cbswap _ | Ccsel _ | Cclz | Cctz
    | Cpopcnt | Cprefetch _ | Catomic _ | Ccmpi _ | Caddv | Cadda | Cadd_pointer
    | Cnegf _ | Cabsf _ | Caddf _ | Csubf _ | Cmulf _ | Cdivf _ | Cpackf32
    | Creinterpret_cast _ | Cstatic_cast _ | Ccmpf _ | Cprobe _
    | Cprobe_is_enabled _ | Copaque _ | Cbeginregion | Cendregion
    | Ctuple_field _ | Cdls_get | Ctls_get | Cdomain_index | Cpoll | Cpause
    | Cthread_self_id ->
      Machtype (Select_utils.oper_result_type op)

let check_machtypes (fundecl : Cmm.fundecl) =
  let vars =
    List.fold_left
      (fun vars (var, ty) -> V.Map.add (VP.var var) ty vars)
      V.Map.empty fundecl.fun_args
  in
  let env =
    { vars;
      handlers = Static_label.Map.empty;
      return_type = fundecl.fun_ret_type
    }
  in
  check_machtype ~dbg:fundecl.fun_dbg ~expected:fundecl.fun_ret_type
    ~what:(fun () ->
      Printf.sprintf "the body of %s" fundecl.fun_name.sym_name)
    (infer_machtype env fundecl.fun_body)
