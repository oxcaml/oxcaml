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
  | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
  | Cconst_float _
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

(* Type checking *)

module V = Backend_var
module VP = Backend_var.With_provenance

type violation =
  | Type_mismatch of
      { what : string;
        expected : Cmm.typ;
        actual : Cmm.typ
      }
  | Incomparable_join of
      { ty1 : Cmm.typ;
        ty2 : Cmm.typ
      }
  | Invalid_cast of
      { target : Cmm.type_component;
        actual : Cmm.typ
      }
  | Invalid_comparison of
      { ty1 : Cmm.typ;
        ty2 : Cmm.typ
      }
  | Atomic_arithmetic_on_value of Cmm.operation
  | Block_size_mismatch of
      { header_words : int;
        field_words : int
      }

exception Violation of violation * Debuginfo.t

type error =
  { function_name : string;
    violation : violation
  }

exception Error of error * Debuginfo.t

let typ_of_float_width : Cmm.float_width -> Cmm.typ = function
  | Float64 -> Cmm.typ_float
  | Float32 -> Cmm.typ_float32

let typ_of_vector_width : Cmm.vector_width -> Cmm.typ = function
  | Vec128 -> Cmm.typ_vec128
  | Vec256 -> Cmm.typ_vec256
  | Vec512 -> Cmm.typ_vec512

let typ_of_vec128_scalar : Cmm.vec128_type -> Cmm.typ = function
  | Float64x2 -> Cmm.typ_float
  | Float32x4 -> Cmm.typ_float32
  | Float16x8 -> Misc.fatal_error "float16x8: scalar type not supported"
  | Int8x16 | Int16x8 | Int32x4 | Int64x2 -> Cmm.typ_naked_int

let typ_of_vec256_scalar : Cmm.vec256_type -> Cmm.typ = function
  | Float64x4 -> Cmm.typ_float
  | Float32x8 -> Cmm.typ_float32
  | Float16x16 -> Misc.fatal_error "float16x16: scalar type not supported"
  | Int8x32 | Int16x16 | Int32x8 | Int64x4 -> Cmm.typ_naked_int

let typ_of_vec512_scalar : Cmm.vec512_type -> Cmm.typ = function
  | Float64x8 -> Cmm.typ_float
  | Float32x16 -> Cmm.typ_float32
  | Float16x32 -> Misc.fatal_error "float16x32: scalar type not supported"
  | Int8x64 | Int16x32 | Int32x16 | Int64x8 -> Cmm.typ_naked_int

let reinterpret_cast_arg_type : Cmm.reinterpret_cast -> Cmm.typ = function
  | Int64_of_value -> Cmm.typ_val
  | Int64_of_pointer -> Cmm.typ_out_of_heap_data_pointer
  | Value_of_int64 -> Cmm.typ_naked_int
  | Float_of_float32 -> Cmm.typ_float32
  | Float32_of_float -> Cmm.typ_float
  | Float_of_int64 -> Cmm.typ_naked_int
  | Int64_of_float -> Cmm.typ_float
  | Float32_of_int32 -> Cmm.typ_naked_int
  | Int32_of_float32 -> Cmm.typ_float32
  | Mask_of_int64 -> Cmm.typ_naked_int
  | Int64_of_mask -> Cmm.typ_mask
  | V128_of_vec width | V256_of_vec width | V512_of_vec width ->
    typ_of_vector_width width

let static_cast_arg_type : Cmm.static_cast -> Cmm.typ = function
  | Float_of_int64 _ -> Cmm.typ_naked_int
  | Int64_of_float width -> typ_of_float_width width
  | Float_of_float32 -> Cmm.typ_float32
  | Float32_of_float -> Cmm.typ_float
  | V128_of_scalar ty -> typ_of_vec128_scalar ty
  | Scalar_of_v128 _ -> Cmm.typ_vec128
  | V256_of_scalar ty -> typ_of_vec256_scalar ty
  | Scalar_of_v256 _ -> Cmm.typ_vec256
  | V512_of_scalar ty -> typ_of_vec512_scalar ty
  | Scalar_of_v512 _ -> Cmm.typ_vec512

type expected_arg_type =
  | Usable_at of Cmm.typ
      (** An argument whose type can be used at the given type. *)
  | Word
      (** An argument that occupies one word of an integer register, of any
          type but a [Naked_int] narrower than a word. *)
  | Any
      (** For arguments whose type is not determined by the operation, e.g.
          arguments to an application whose signature is not known. They are
          read as whole words, so none is a [Naked_int] narrower than a word. *)

type expected_arg_types =
  | Args of expected_arg_type list
      (** Exactly as many arguments as listed, checked slotwise. *)
  | Any_number_of of expected_arg_type
      (** Any number of arguments, each checked against the given
          constraint. *)
  | Args_then_any_number_of of expected_arg_type list * expected_arg_type
      (** At least the listed arguments, checked slotwise, followed by any
          number of arguments checked against the second constraint. *)

let value = Usable_at Cmm.typ_val

let naked_int = Usable_at Cmm.typ_naked_int

(* An address: any [Val], [Out_of_heap_data_pointer] or [Addr]. *)
let address = Usable_at Cmm.typ_addr

(* The header of a block, if it is a constant. *)
let constant_block_header (header : Cmm.expression) =
  match header with
  | Cconst_int (header, _) ->
    Some (Cmm_helpers.decode_block_header (Nativeint.of_int header))
  | Cconst_natint (header, _) -> Some (Cmm_helpers.decode_block_header header)
  | Cconst_tagged_int _ | Cconst_float32 _ | Cconst_float _ | Cconst_vec128 _
  | Cconst_vec256 _ | Cconst_vec512 _ | Cconst_mask _ | Cconst_symbol _
  | Cvar _ | Clet _ | Cphantom_let _ | Cname_for_debugger _ | Ctuple _ | Cop _
  | Csequence _ | Cifthenelse _ | Cswitch _ | Ccatch _ | Cexit _ | Cinvalid _
    ->
    None

(* The number of words at the start of a block that the GC scans. [None] if
   the scanned words are not all values. *)
let scanned_words
    ({ tag; wosize; scannable_prefix } : Cmm_helpers.decoded_block_header) =
  if tag >= Obj.no_scan_tag
  then Some 0
  else if tag = Obj.closure_tag || tag = Obj.infix_tag || tag = Obj.cont_tag
  then None
  else
    match scannable_prefix with
    | Some scannable_prefix -> Some scannable_prefix
    | None -> Some wosize

(* The types an operation expects for its arguments. [Ccmpi] and [Cword_cast]
   are handled separately, since the types of their arguments depend on each
   other. So are [Craise], whose extra arguments depend on the trap stack, and
   the allocation of a block whose fields depend on its header. *)
let oper_arg_types : Cmm.operation -> expected_arg_types = function
  | Capply _ ->
    Args_then_any_number_of ([Usable_at Cmm.typ_code_pointer], Any)
  | Cextcall { ty_args = []; _ } ->
    (* An empty [ty_args] means "all arguments are machine words". *)
    Any_number_of Word
  | Cextcall { ty_args = _ :: _ as ty_args; _ } ->
    Args
      (List.concat_map
         (fun (ty_arg : Cmm.exttype) ->
           match ty_arg with
           | XInt -> [value]
           | XInt8 | XInt16 | XInt32 | XInt64 -> [naked_int]
           | XMask -> [Usable_at Cmm.typ_mask]
           | XFloat32 -> [Usable_at Cmm.typ_float32]
           | XFloat -> [Usable_at Cmm.typ_float]
           | XVec128 -> [Usable_at Cmm.typ_vec128]
           | XVec256 -> [Usable_at Cmm.typ_vec256]
           | XVec512 -> [Usable_at Cmm.typ_vec512]
           | XDummy_int | XDummy_float -> [Usable_at Cmm.typ_void]
           | XFat_pointer -> [value; naked_int])
         ty_args)
  | Cload _ -> Args [address]
  | Calloc (_, kind) ->
    let all_fields =
      match kind with
      | Alloc_block_kind_other ->
        (* See [alloc_other_arg_types]. *)
        Any
      | Alloc_block_kind_float | Alloc_block_kind_float_array ->
        Usable_at Cmm.typ_float
      | Alloc_block_kind_int_u_array | Alloc_block_kind_int64_u_array ->
        naked_int
      | Alloc_block_kind_mask | Alloc_block_kind_mask_u_array ->
        Usable_at Cmm.typ_mask
      | Alloc_block_kind_vec128_u_array -> Usable_at Cmm.typ_vec128
      | Alloc_block_kind_vec256_u_array -> Usable_at Cmm.typ_vec256
      | Alloc_block_kind_vec512_u_array -> Usable_at Cmm.typ_vec512
      | Alloc_block_kind_closure | Alloc_block_kind_boxed_int _
      | Alloc_block_kind_float32 | Alloc_block_kind_vec128
      | Alloc_block_kind_vec256 | Alloc_block_kind_vec512
      | Alloc_block_kind_float32_u_array | Alloc_block_kind_int8_u_array
      | Alloc_block_kind_int16_u_array | Alloc_block_kind_int32_u_array ->
        (* Closures and custom blocks mix code pointers, raw words and
           payloads; packed unboxed arrays mix packed words with a raw last
           element. *)
        Any
    in
    Args_then_any_number_of ([naked_int (* header *)], all_fields)
  | Cstore (memory_chunk, _) ->
    Args [address; Usable_at (Cmm.typ_of_memory_chunk memory_chunk)]
  | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Cmuli64 _ | Cand
  | Cor | Cxor | Clsl | Clsr | Casr ->
    Args [naked_int; naked_int]
  | Cnot | Cclz | Cctz | Cpopcnt | Cbswap _ -> Args [naked_int]
  | Caddi128 | Csubi128 -> Args [naked_int; naked_int; naked_int; naked_int]
  | Ccsel ty -> Args [naked_int; Usable_at ty; Usable_at ty]
  | Cprefetch _ -> Args [address]
  | Catomic { op; size } -> (
    let operand =
      match size with Word_val _ -> value | Thirtytwo | Sixtyfour -> naked_int
    in
    match op with
    | Fetch_and_add | Add | Sub | Land | Lor | Lxor | Exchange ->
      Args [operand; address]
    | Compare_set | Compare_exchange -> Args [operand; operand; address])
  | Caddv -> Args [value; naked_int]
  | Cadda -> Args [address; naked_int]
  | Cnegf width | Cabsf width -> Args [Usable_at (typ_of_float_width width)]
  | Caddf width | Csubf width | Cmulf width | Cdivf width | Ccmpf (width, _) ->
    let ty = Usable_at (typ_of_float_width width) in
    Args [ty; ty]
  | Cpackf32 ->
    (* Two float32s held in the low bits of float registers. *)
    Args [Usable_at Cmm.typ_float; Usable_at Cmm.typ_float]
  | Creinterpret_cast cast ->
    Args [Usable_at (reinterpret_cast_arg_type cast)]
  | Cstatic_cast cast -> Args [Usable_at (static_cast_arg_type cast)]
  | Cextend_int { from; signedness = _ } ->
    Args [Usable_at [| Naked_int from |]]
  | Craise _ ->
    (* See [raise_arg_types]. *)
    Args_then_any_number_of ([value], Any)
  | Cprobe _ -> Any_number_of Any
  | Copaque ty -> Args [Usable_at ty]
  | Cprobe_is_enabled _ | Cbeginregion | Cdls_get | Ctls_get | Cdomain_index
  | Cpoll | Cpause | Cthread_self_id ->
    Args []
  | Cendregion -> Args [naked_int]
  | Ctuple_field (_, fields_ty) ->
    Args [Usable_at (Array.concat (Array.to_list fields_ty))]
  | Ccmpi _ -> Args [Any; Any]
  | Cword_cast _ -> Args [Word]

type inferred_type =
  | Type of Cmm.typ
  | Never_returns

(* The types that occupy a word of an integer register differ in what the
   word can be compared with. *)
type word_class =
  | Integer
  | Pointer
  | Code
  | Not_a_word

let word_class (ty : Cmm.typ) =
  match ty with
  | [| component |] -> (
    match component with
    | Naked_int Int64 -> Integer
    | Val _ | Out_of_heap_data_pointer | Addr -> Pointer
    | Code_pointer -> Code
    | Naked_int (Int32 | Int16 | Int8)
    | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask ->
      Not_a_word)
  | _ -> Not_a_word

let is_word ty =
  match word_class ty with
  | Integer | Pointer | Code -> true
  | Not_a_word -> false

(* Whether a word of type [actual] can be used where one of type [expected] is
   expected. A [Val] can be used at any other class of [Val]: typing and
   Flambda are trusted for this. For example, the result of a polymorphic
   function can be bound to a variable that only holds tagged integers. *)
let component_usable_at ~(expected : Cmm.type_component)
    (actual : Cmm.type_component) =
  match expected, actual with
  | Val _, Val _ -> true
  | ( ( Val _ | Out_of_heap_data_pointer | Addr | Naked_int _ | Code_pointer
      | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask ),
      _ ) ->
    Cmm.ge_component expected actual

let usable_at ~(expected : Cmm.typ) (actual : Cmm.typ) =
  Array.length expected = Array.length actual
  && Array.for_all2
       (fun expected actual -> component_usable_at ~expected actual)
       expected actual

(* [what] is only evaluated on error. *)
let check_type ~dbg ~(what : unit -> string) ~(expected : Cmm.typ)
    (actual : inferred_type) =
  match actual with
  | Never_returns -> ()
  | Type actual ->
    if not (usable_at ~expected actual)
    then
      raise
        (Violation (Type_mismatch { what = what (); expected; actual }, dbg))

let join_inferred_types ~dbg ty1 ty2 : inferred_type =
  match ty1, ty2 with
  | Never_returns, ty | ty, Never_returns -> ty
  | Type ty1, Type ty2 -> (
    let lub =
      if Array.length ty1 <> Array.length ty2
      then None
      else
        Misc.Stdlib.Array.all_somes (Array.map2 Cmm.lub_component_opt ty1 ty2)
    in
    match lub with
    | Some lub -> Type lub
    | None -> raise (Violation (Incomparable_join { ty1; ty2 }, dbg)))

let join_inferred_type_list ~dbg tys : inferred_type =
  List.fold_left (join_inferred_types ~dbg) Never_returns tys

(* The size in words of the fields of a block, as instruction selection
   computes it. [None] if a field never returns. *)
let field_words (field_tys : inferred_type list) =
  let rec field_bytes bytes = function
    | [] -> Some bytes
    | Never_returns :: _ -> None
    | Type ty :: field_tys ->
      field_bytes (bytes + Select_utils.size_typ ty) field_tys
  in
  Option.map
    (fun bytes -> (bytes + Arch.size_addr - 1) / Arch.size_addr)
    (field_bytes 0 field_tys)

(* The arguments of the allocation of a block of kind [Alloc_block_kind_other]:
   the header, then the fields. The fields must fill the block, and those that
   the GC scans must be values. Mixed blocks are also allocated with this kind:
   the fields after their scannable prefix may be unboxed. *)
let alloc_other_arg_types ~dbg (args : Cmm.expression list)
    (arg_tys : inferred_type list) : expected_arg_types =
  let scanned_fields =
    match args, arg_tys with
    | header :: _, _ :: field_tys -> (
      match constant_block_header header with
      | None -> 0
      | Some header -> (
        (match field_words field_tys with
        | Some field_words when field_words <> header.wosize ->
          raise
            (Violation
               ( Block_size_mismatch
                   { header_words = header.wosize; field_words },
                 dbg ))
        | Some _ | None -> ());
        match scanned_words header with
        | None -> 0
        | Some scanned_words ->
          (* There are fewer fields than scanned words only if a field never
             returns, or occupies several words and so is not a value. *)
          Int.min scanned_words (List.length field_tys)))
    | [], _ | _, [] -> 0
  in
  Args_then_any_number_of
    (naked_int (* header *) :: List.init scanned_fields (fun _ -> value), Any)

(* The exception handlers that are installed, innermost first, if known. *)
type trap_stack =
  | Known of Static_label.t list
  | Unknown

type typechecking_env =
  { vars : Cmm.typ V.Map.t;
    handlers : Cmm.typ list Static_label.Map.t;
    return_type : Cmm.typ;
    fun_dbg : Debuginfo.t;
    trap_stack : trap_stack;
    handler_trap_stacks : Static_label.t list Static_label.Map.t ref
        (** The trap stack on entry to each handler that an exit jumps to or
            installs. As in instruction selection, an exit determines the trap
            stack of its handler, so the handlers of a catch are checked after
            the code that exits to them. *)
  }

let record_handler_trap_stack env label trap_stack =
  let trap_stacks = env.handler_trap_stacks in
  if not (Static_label.Map.mem label !trap_stacks)
  then trap_stacks := Static_label.Map.add label trap_stack !trap_stacks

(* Records the trap stacks of the handlers that an exit with the given trap
   actions installs, and of [label], the handler it jumps to, if any. *)
let record_exit env ~(label : Static_label.t option)
    (trap_actions : Cmm.trap_action list) =
  match env.trap_stack with
  | Unknown -> ()
  | Known trap_stack -> (
    let trap_stack =
      List.fold_left
        (fun trap_stack (trap_action : Cmm.trap_action) ->
          match trap_stack, trap_action with
          | None, (Push _ | Pop _) | Some [], Pop _ -> None
          | Some trap_stack, Push handler ->
            (* An exception handler runs with the handlers that were installed
               before it. *)
            record_handler_trap_stack env handler trap_stack;
            Some (handler :: trap_stack)
          | Some (_ :: trap_stack), Pop _ -> Some trap_stack)
        (Some trap_stack) trap_actions
    in
    match label, trap_stack with
    | Some label, Some trap_stack ->
      record_handler_trap_stack env label trap_stack
    | None, _ | _, None -> ())

(* The arguments of a raise: the exception, then the extra arguments of the
   innermost exception handler, as in [Cfg_selectgen.emit_expr_raise]. *)
let raise_arg_types env : expected_arg_types =
  let unknown_extra_args = Args_then_any_number_of ([value], Any) in
  match env.trap_stack with
  | Unknown -> unknown_extra_args
  | Known [] -> Args [value]
  | Known (handler :: _) -> (
    match Static_label.Map.find_opt handler env.handlers with
    | Some (_exn :: extra_args) ->
      Args (value :: List.map (fun ty -> Usable_at ty) extra_args)
    | Some [] | None -> unknown_extra_args)

let concat_inferred_types tys : inferred_type =
  let rec collect rev_tys = function
    | [] -> Type (Array.concat (List.rev rev_tys))
    | Never_returns :: _ -> Never_returns
    | Type ty :: tys -> collect (ty :: rev_tys) tys
  in
  collect [] tys

let rec infer_type env (expr : Cmm.expression) : inferred_type =
  match expr with
  | Cconst_int _ | Cconst_natint _ -> Type Cmm.typ_naked_int
  | Cconst_tagged_int _ -> Type Cmm.typ_tagged_int
  | Cconst_symbol (sym, _) -> Type sym.sym_type
  | Cconst_float _ -> Type Cmm.typ_float
  | Cconst_float32 _ -> Type Cmm.typ_float32
  | Cconst_vec128 _ -> Type Cmm.typ_vec128
  | Cconst_vec256 _ -> Type Cmm.typ_vec256
  | Cconst_vec512 _ -> Type Cmm.typ_vec512
  | Cconst_mask _ -> Type Cmm.typ_mask
  | Cvar var -> (
    match V.Map.find_opt var env.vars with
    | Some ty -> Type ty
    | None ->
      Misc.fatal_errorf "Cmm type check failed: unbound variable %a" V.print
        var)
  | Clet (var, defining_expr, body) -> (
    match infer_type env defining_expr with
    | Never_returns -> Never_returns
    | Type ty ->
      infer_type { env with vars = V.Map.add (VP.var var) ty env.vars } body)
  | Cphantom_let (_, _, body) | Cname_for_debugger (_, body) ->
    infer_type env body
  | Ctuple exprs -> concat_inferred_types (List.map (infer_type env) exprs)
  | Cop (op, args, dbg) -> typecheck_cop env op args dbg
  | Csequence (expr1, expr2) -> (
    match infer_type env expr1 with
    | Never_returns -> Never_returns
    | Type _ -> infer_type env expr2)
  | Cifthenelse (cond, _, _, ifso, _, _, ifnot, dbg) -> (
    let cond_ty = infer_type env cond in
    check_type ~dbg
      ~what:(fun () -> "the condition of an if-then-else")
      ~expected:Cmm.typ_naked_int cond_ty;
    match cond_ty with
    | Never_returns -> Never_returns
    | Type _ ->
      join_inferred_types ~dbg (infer_type env ifso) (infer_type env ifnot))
  | Cswitch (scrutinee, _, cases, dbg) -> (
    let scrutinee_ty = infer_type env scrutinee in
    check_type ~dbg
      ~what:(fun () -> "the scrutinee of a switch")
      ~expected:Cmm.typ_naked_int scrutinee_ty;
    match scrutinee_ty with
    | Never_returns -> Never_returns
    | Type _ ->
      join_inferred_type_list ~dbg
        (Array.to_list
           (Array.map (fun (case, _, _) -> infer_type env case) cases)))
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
    let body_ty = infer_type env body in
    let infer_handler_type (handler : Cmm.static_handler) trap_stack =
      let env =
        { env with
          vars =
            List.fold_left
              (fun vars (var, ty) -> V.Map.add (VP.var var) ty vars)
              env.vars handler.params;
          trap_stack
        }
      in
      infer_type env handler.body
    in
    (* A handler is checked once an exit has determined its trap stack. The
       handlers that are left have no exit in reachable code. *)
    let rec infer_handler_types handlers =
      let known, unknown =
        List.partition_map
          (fun (handler : Cmm.static_handler) ->
            match
              Static_label.Map.find_opt handler.label !(env.handler_trap_stacks)
            with
            | Some trap_stack -> Left (handler, trap_stack)
            | None -> Right handler)
          handlers
      in
      match known with
      | [] ->
        List.map (fun handler -> infer_handler_type handler Unknown) unknown
      | _ :: _ ->
        let known_tys =
          List.map
            (fun (handler, trap_stack) ->
              infer_handler_type handler (Known trap_stack))
            known
        in
        known_tys @ infer_handler_types unknown
    in
    join_inferred_type_list ~dbg:env.fun_dbg
      (body_ty :: infer_handler_types handlers)
  | Cexit (label, args, trap_actions) ->
    (* Compare exit arguments and handler parameters after flattening their
       types into components. *)
    let args_ty = concat_inferred_types (List.map (infer_type env) args) in
    (match label with
    | Return_lbl ->
      record_exit env ~label:None trap_actions;
      check_type ~dbg:env.fun_dbg
        ~what:(fun () -> "the result of the function")
        ~expected:env.return_type args_ty
    | Lbl label -> (
      record_exit env ~label:(Some label) trap_actions;
      match Static_label.Map.find_opt label env.handlers with
      | None ->
        (* Exits to out-of-scope handlers are reported during selection. *)
        ()
      | Some param_tys ->
        check_type ~dbg:env.fun_dbg ~expected:(Array.concat param_tys) args_ty
          ~what:(fun () ->
            Format.asprintf "the argument list of an exit to %a"
              Static_label.format label)));
    Never_returns
  | Cinvalid _ -> Never_returns

and typecheck_cop env (op : Cmm.operation) (args : Cmm.expression list) dbg :
    inferred_type =
  let arg_tys = List.map (infer_type env) args in
  let dbg = if Debuginfo.is_none dbg then env.fun_dbg else dbg in
  let check_arg arg_index expected actual =
    let what () =
      Format.asprintf "argument %d of the operation [%s]" (arg_index + 1)
        (Printcmm.operation Debuginfo.none op)
    in
    match expected, actual with
    | (Usable_at _ | Word | Any), Never_returns -> ()
    | Usable_at expected, Type _ -> check_type ~dbg ~expected actual ~what
    | Any, Type actual_ty ->
      let expected =
        Array.map
          (fun (component : Cmm.type_component) : Cmm.type_component ->
            match component with
            | Naked_int _ -> Naked_int Int64
            | Val _ | Out_of_heap_data_pointer | Addr | Code_pointer | Float
            | Float32 | Vec128 | Vec256 | Vec512 | Mask ->
              component)
          actual_ty
      in
      check_type ~dbg ~expected actual ~what
    | Word, Type actual ->
      if not (is_word actual)
      then
        raise
          (Violation
             ( Type_mismatch
                 { what = what (); expected = Cmm.typ_naked_int; actual },
               dbg ))
  in
  let arity_error expected_arity =
    Misc.fatal_errorf
      "Cmm type check failed%a: operation %s expects %s arguments but is \
       given %d"
      Debuginfo.print_compact dbg
      (Printcmm.operation Debuginfo.none op)
      expected_arity (List.length args)
  in
  let expected_arg_types =
    match[@warning "-fragile-match"] op with
    | Craise _ -> raise_arg_types env
    | Calloc (_, Alloc_block_kind_other) ->
      alloc_other_arg_types ~dbg args arg_tys
    | Catomic
        { op = Fetch_and_add | Add | Sub | Land | Lor | Lxor;
          size = Word_val _
        } ->
      (* The result of arithmetic on a value need not be a value of the class
         that the operation gives. Arithmetic on tagged integers is done at
         [Sixtyfour]. *)
      raise (Violation (Atomic_arithmetic_on_value op, dbg))
    | _ -> oper_arg_types op
  in
  (match expected_arg_types with
  | Args expected_tys ->
    if List.compare_lengths expected_tys args <> 0
    then arity_error (string_of_int (List.length expected_tys));
    List.iteri
      (fun arg_index (expected, actual) -> check_arg arg_index expected actual)
      (List.combine expected_tys arg_tys)
  | Any_number_of expected ->
    List.iteri
      (fun arg_index actual -> check_arg arg_index expected actual)
      arg_tys
  | Args_then_any_number_of (expected_prefix, expected_rest) ->
    if List.compare_lengths expected_prefix args > 0
    then
      arity_error
        (Printf.sprintf "at least %d" (List.length expected_prefix));
    let rec check_args arg_index expected_prefix arg_tys =
      match arg_tys with
      | [] -> ()
      | actual :: arg_tys ->
        let expected, expected_prefix =
          match expected_prefix with
          | expected :: expected_prefix -> expected, expected_prefix
          | [] -> expected_rest, []
        in
        check_arg arg_index expected actual;
        check_args (arg_index + 1) expected_prefix arg_tys
    in
    check_args 0 expected_prefix arg_tys);
  let arg_tys =
    List.fold_right
      (fun arg_ty arg_tys ->
        match arg_ty, arg_tys with
        | Never_returns, _ | _, None -> None
        | Type ty, Some tys -> Some (ty :: tys))
      arg_tys (Some [])
  in
  match arg_tys with
  | None -> Never_returns
  | Some arg_tys -> (
    match op with
    | Craise _ | Cextcall { returns = false; _ } | Capply { returns = false; _ }
      ->
      Never_returns
    | Ccmpi _ -> (
      match arg_tys with
      | [ty1; ty2] ->
        (* Integers are compared with integers, and pointers with pointers. *)
        let comparable =
          match word_class ty1, word_class ty2 with
          | Integer, Integer | Pointer, Pointer | Code, Code -> true
          | (Integer | Pointer | Code | Not_a_word), _ -> false
        in
        if not comparable
        then raise (Violation (Invalid_comparison { ty1; ty2 }, dbg));
        Type Cmm.typ_naked_int
      | [] | [_] | _ :: _ :: _ :: _ -> arity_error "2")
    | Cword_cast target -> (
      match arg_tys with
      | [actual] ->
        (* Any word can be cast to [Naked_int]. Only a [Naked_int] can be cast
           to another type, and not to [Addr]: a pointer that the GC might
           invalidate must come from the value it is derived from. *)
        let valid =
          match target with
          | Naked_int _ -> is_word actual
          | Val _ | Out_of_heap_data_pointer | Code_pointer -> (
            match word_class actual with
            | Integer -> true
            | Pointer | Code | Not_a_word -> false)
          | Addr | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask -> false
        in
        if not valid
        then raise (Violation (Invalid_cast { target; actual }, dbg));
        Type [| target |]
      | [] | _ :: _ :: _ -> arity_error "1")
    | Cadda -> (
      match arg_tys with
      | [[| base |]; _] ->
        (* The sum is an [Out_of_heap_data_pointer] if the base is a pointer
           that the GC can ignore, and an [Addr] otherwise. *)
        Type [| Cmm.lub_component base Out_of_heap_data_pointer |]
      | _ -> Type Cmm.typ_addr)
    | Cextcall { returns = true; _ }
    | Capply { returns = true; _ }
    | Cload _ | Calloc _ | Cstore _ | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _
    | Cmodi _ | Caddi128 | Csubi128 | Cmuli64 _ | Cand | Cor | Cxor | Cnot
    | Clsl | Clsr | Casr | Cbswap _ | Ccsel _ | Cclz | Cctz | Cpopcnt
    | Cprefetch _ | Catomic _ | Caddv | Cnegf _ | Cabsf _ | Caddf _ | Csubf _
    | Cmulf _ | Cdivf _ | Cpackf32 | Creinterpret_cast _ | Cstatic_cast _
    | Cextend_int _ | Ccmpf _ | Cprobe _ | Cprobe_is_enabled _ | Copaque _
    | Cbeginregion | Cendregion | Ctuple_field _ | Cdls_get | Ctls_get
    | Cdomain_index | Cpoll | Cpause | Cthread_self_id ->
      Type (Select_utils.oper_result_type op))

let check_machtypes (fundecl : Cmm.fundecl) =
  let vars =
    List.fold_left
      (fun vars (var, ty) -> V.Map.add (VP.var var) ty vars)
      V.Map.empty fundecl.fun_args
  in
  let env =
    { vars;
      handlers = Static_label.Map.empty;
      return_type = fundecl.fun_ret_type;
      fun_dbg = fundecl.fun_dbg;
      trap_stack = Known [];
      handler_trap_stacks = ref Static_label.Map.empty
    }
  in
  try
    check_type ~dbg:fundecl.fun_dbg ~expected:fundecl.fun_ret_type
      ~what:(fun () -> "the result of the function")
      (infer_type env fundecl.fun_body)
  with Violation (violation, dbg) ->
    raise
      (Error ({ function_name = fundecl.fun_name.sym_name; violation }, dbg))

let report_error ppf { function_name; violation } =
  let typ ty = Format.asprintf "%a" Printcmm.typ ty in
  Format_doc.fprintf ppf "In the Cmm of the function %s,@ " function_name;
  (match violation with
  | Type_mismatch { what; expected; actual } ->
    Format_doc.fprintf ppf "%s has type %s but type %s was expected." what
      (typ actual) (typ expected)
  | Incomparable_join { ty1; ty2 } ->
    Format_doc.fprintf ppf
      "two branches of one control flow construct have the incompatible \
       types %s and %s."
      (typ ty1) (typ ty2)
  | Invalid_cast { target; actual } ->
    Format_doc.fprintf ppf
      "a word of type %s is cast to type %s."
      (typ actual)
      (typ [| target |])
  | Invalid_comparison { ty1; ty2 } ->
    Format_doc.fprintf ppf
      "a word of type %s is compared with one of type %s."
      (typ ty1) (typ ty2)
  | Atomic_arithmetic_on_value op ->
    Format_doc.fprintf ppf
      "the operation [%s] does arithmetic on a value."
      (Printcmm.operation Debuginfo.none op)
  | Block_size_mismatch { header_words; field_words } ->
    Format_doc.fprintf ppf
      "the header of a new block gives it %d words but its fields occupy %d."
      header_words field_words);
  Format_doc.fprintf ppf
    "@ Unless the code uses an unsafe primitive at types whose layouts \
     differ, this is a bug in the compiler: please report it.@ (Pass \
     -dcmm-no-check-machtypes to disable this check.)"

let () =
  Location.register_error_of_exn (function
    | Error (err, dbg) ->
      let loc = Debuginfo.to_location dbg in
      Some (Location.error_of_printer ~loc report_error err)
    | _ -> None)
