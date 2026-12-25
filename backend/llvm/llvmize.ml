(******************************************************************************
 *                                  OxCaml                                    *
 *                       Yusuf Onur Üşümez, Jane Street                       *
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
(*= OxCaml-Written-By: human, ai:fable-5.2
    OxCaml-Review-Status: ai:fable-5.2:xhigh *)
[@@@ocaml.warning "+a-40-41-42"]

module String = Misc.Stdlib.String

module List = struct
  include List
  include Misc.Stdlib.List
end

module CL = Cfg_with_layout
module DLL = Doubly_linked_list
module LL = Llvm_ir
module V = LL.Value
module T = LL.Type
module E = LL.Function.Emitter
module I = LL.Instruction
module F = LL.Format

type error =
  | Llvm_tool_failed of (string * int)
  | Unsupported_target

exception Error of error

let fail name = Misc.fatal_errorf "Llvmize.%s" name

let fail_msg ?name fmt =
  let name = match name with Some name -> "." ^ name | None -> "" in
  Format.kasprintf (fun msg -> Misc.fatal_errorf "Llvmize%s: %s" name msg) fmt

let fail_if_not ?msg name cond =
  if not cond
  then match msg with None -> fail name | Some msg -> fail_msg ~name "%s" msg

let not_implemented_aux pp_instr ?msg i =
  fail_msg "unimplemented instruction: %a %a" pp_instr i
    (Format.pp_print_option
       ~none:(fun ppf () -> Format.fprintf ppf "(no msg)")
       (fun ppf msg -> Format.fprintf ppf "(%s)" msg))
    msg

let not_implemented_basic = not_implemented_aux Printcfg.basic

let not_implemented_terminator = not_implemented_aux Printcfg.terminator

(* Where [Reg.t]s map to in the IR. Every access to a slot uses the type of its
   register. *)
module Slot = struct
  type t =
    | Alloca of LL.Value.t
    | Domain_state of { offset : int }
end

(* The state of the function being emitted *)
module Fun_info = struct
  type t =
    { emitter : LL.Function.Emitter.t;
      params : Reg.t array; (* The function's parameters, at their locations *)
      slots : Slot.t Reg.Tbl.t;
      trap_blocks : LL.Value.t Label.Tbl.t; (* [prev_trap; handler_addr] *)
      mutable extcall_stack_args_buffer : LL.Value.t option
          (* Buffer for the stack arguments of C calls *)
    }

  let create emitter ~params =
    { emitter;
      params;
      slots = Reg.Tbl.create 0;
      trap_blocks = Label.Tbl.create 0;
      extcall_stack_args_buffer = None
    }

  let slot t reg =
    match Reg.Tbl.find_opt t.slots reg with
    | Some slot -> slot
    | None -> fail_msg ~name:"Fun_info.slot" "no slot for %a" Printreg.reg reg

  let has_slot t reg = Reg.Tbl.mem t.slots reg

  let add_slot t reg slot = Reg.Tbl.add t.slots reg slot

  let trap_block t label =
    match Label.Tbl.find_opt t.trap_blocks label with
    | Some trap_block -> trap_block
    | None -> fail_msg ~name:"Fun_info.trap_block" "unknown handler"
end

type t =
  { output_prefix : string;
    ppf_dump : Format.formatter;
    mutable sourcefile : string option; (* gets set in [begin_assembly] *)
    mutable asm_filename : string option; (* gets set in [open_out] *)
    mutable obj_filename : string option;
        (* Set in [open_out] when llc emits the object file directly *)
    mutable current_fun_info : Fun_info.t option;
        (* Maintains the state of the current function (reset for every
           function) *)
    mutable function_defs : LL.Function.t list;
    mutable data_defs : LL.Data.t list;
    mutable defined_symbols : String.Set.t; (* Global symbols defined so far *)
    mutable referenced_symbols : String.Set.t;
        (* Global symbols referenced so far *)
    mutable called_intrinsics : LL.Fundecl.t String.Map.t;
        (* Names + signatures (args, ret) of LLVM intrinsics called so far. Note
           that external functions are treated as symbols and are not declared
           to avoid type mismatches, but intrinsics must be declared with their
           signatures. *)
    mutable uses_personality : bool;
    mutable frame_info_rev : int list list;
        (* The lengths of the blocks allocated by each call to the GC, latest
           first. See [statepoint_id_attr]. *)
    mutable num_frame_info : int
  }

let get_fun_info t =
  match t.current_fun_info with
  | Some fun_info -> fun_info
  | None -> fail_msg ~name:"get_fun_info" "not_available"

let reset_fun_info t emitter ~params =
  t.current_fun_info <- Some (Fun_info.create emitter ~params)

(* t interface *)

let current_compilation_unit = ref None

let get_current_compilation_unit msg =
  match !current_compilation_unit with
  | Some t -> t
  | None -> fail_msg "current compilation unit not set (%s)" msg

let create ~output_prefix ~ppf_dump =
  { output_prefix;
    asm_filename = None;
    obj_filename = None;
    sourcefile = None;
    ppf_dump;
    current_fun_info = None;
    function_defs = [];
    data_defs = [];
    defined_symbols = String.Set.empty;
    referenced_symbols = String.Set.empty;
    called_intrinsics = String.Map.empty;
    uses_personality = false;
    frame_info_rev = [];
    num_frame_info = 0
  }

let add_called_intrinsic t name ~args ~res =
  fail_if_not ~msg:"expected intrinsic" "add_called_intrinsic"
    (String.begins_with name ~prefix:"llvm");
  let fundecl = LL.Fundecl.create name args res in
  (match String.Map.find_opt name t.called_intrinsics with
  | None -> ()
  | Some fundecl' ->
    fail_if_not ~msg:"incompatible signatures" "add_called_intrinsic"
      (LL.Fundecl.equal fundecl fundecl'));
  t.called_intrinsics <- String.Map.add name fundecl t.called_intrinsics

let add_defined_symbol t sym_name =
  t.defined_symbols <- String.Set.add sym_name t.defined_symbols

let add_referenced_symbol t sym_name =
  t.referenced_symbols <- String.Set.add sym_name t.referenced_symbols

(* Note that these need to be reversed while emitting *)

let add_function_def t fundef = t.function_defs <- fundef :: t.function_defs

let add_data_def t data_def = t.data_defs <- data_def :: t.data_defs

let complete_func_def t =
  add_function_def t (E.get_fun (get_fun_info t).emitter);
  t.current_fun_info <- None

let gc_name = "oxcaml" (* The name of the [GCStrategy] we use in LLVM *)

let target_triple = "x86_64-unknown-linux-gnu"

let data_layout =
  String.concat "-"
    [ "e";
      "m:e";
      "p270:32:32";
      "p271:32:32";
      "p272:64:64";
      "i64:64";
      "i128:128";
      "f80:128";
      "n8:16:32:64";
      "S128";
      (* GC pointers ([addrspace(1)]) are non-integral, so that LLVM never
         converts them to integers and back. *)
      (* CR yusumez: Use "pu1" (unstable representation) once our LLVM is based
         on LLVM >= 22. *)
      "ni:1" ]

(* The exception handling personality LLVM knows OxCaml exceptions by. It is
   never called. *)
let personality = "caml_oxcaml_personality"

(* Runtime registers. These are registers that get threaded through function
   arguments and returns and are pinned to particular physical registers via the
   calling convention. Note that we treat them similarly to [Reg.t]s, where we
   alloca them in the entry block and access them through load/stores. to be
   simplified by mem2reg in LLVM. We assume they are [i64]s while threading
   through functions. *)
(* CR yusumez: [caml_raise_stack_overflow_nat] reads R14 and R15 at the
   instruction that overflows the stack, where they only hold the runtime
   registers if it is a call or the stack probe of a prologue (as in deep
   recursions). *)

let domainstate_ptr = V.of_ident ~typ:T.ptr (LL.Ident.local "ds")

let allocation_ptr = V.of_ident ~typ:T.ptr (LL.Ident.local "alloc")

let runtime_regs = [domainstate_ptr; allocation_ptr]

let runtime_reg_idents = List.map V.get_ident_exn runtime_regs

(* Registers living in the domain state are already stored in the appropriate
   address as arguments or when returned, so we don't touch them while doing a
   call / return *)
let reg_list_for_call regs =
  Array.to_list regs |> List.filter (fun reg -> not (Reg.is_domainstate reg))

(* Results that fit in neither registers nor the domain state go on the stack,
   which the LLVM calling convention does not support (unlike arguments). *)
(* CR yusumez: Support results on the stack. *)
let reject_stack_results ~func (regs : Reg.t array) =
  let on_stack (reg : Reg.t) =
    match reg.loc with
    | Stack (Incoming _ | Outgoing _ | Local _) -> true
    | Stack (Domainstate _) | Unknown | Reg _ -> false
  in
  if Array.exists on_stack regs
  then
    fail_msg ~name:"stack_locations"
      "%s has more results than fit in registers and the domain state, which \
       the LLVM backend does not support"
      func

let make_ret_type ret_types =
  let runtime_reg_types = List.map (fun _ -> T.i64) runtime_regs in
  T.(Struct [Struct runtime_reg_types; Struct ret_types])

(* Filters out return types to be passed via domain state since they aren't
   dealt with in LLVM's calling conventions *)
let filter_ds_and_make_ret_type ~fun_name ret_machtype =
  let cc_regs = Proc.loc_results_return ret_machtype in
  reject_stack_results ~func:fun_name cc_regs;
  let actual_ret_types = reg_list_for_call cc_regs |> List.map T.of_reg in
  make_ret_type actual_ret_types

let make_arg_types arg_types =
  List.map (fun _ -> T.i64) runtime_regs @ arg_types

let emit_ins ?comment ?res_ident t op =
  let fun_info = get_fun_info t in
  E.ins ?comment ?res_ident fun_info.emitter op

let emit_ins_no_res ?comment t op =
  let fun_info = get_fun_info t in
  E.ins_no_res ?comment fun_info.emitter op

let emit_label t label_value =
  let fun_info = get_fun_info t in
  E.label_def fun_info.emitter (V.get_ident_exn label_value)

let emit_comment t fmt =
  let fun_info = get_fun_info t in
  F.kasprintf (fun s -> E.comment fun_info.emitter s) fmt

(* Common helpers *)

let declare_llvm_intrinsic t name args res_type =
  let name = "llvm." ^ name in
  add_called_intrinsic t name ~args:(List.map V.get_type args) ~res:res_type;
  LL.Ident.global name

let llvm_intrinsic_call_ins t name args res_type =
  I.call
    ~func:(declare_llvm_intrinsic t name args res_type)
    ~args ~res_type ~attrs:[] ~cc:Default ~tail:May_tail ()

let call_llvm_intrinsic t name args res_type =
  emit_ins t (llvm_intrinsic_call_ins t name args (Some res_type))

let call_llvm_intrinsic_no_res t name args =
  emit_ins_no_res t (llvm_intrinsic_call_ins t name args None)

(* [llvm.oxcaml.gc.ptrtoint] and [llvm.oxcaml.gc.inttoptr] are opaque wrappers
   around [inttoptr] and [ptrtoint] respectively. They are marked as writing
   inaccessible memory so that LLVM doesn't move [Val]s across GC points. They
   are then lowered by the RS4GC pass where proper relocations are inserted. *)

let cast t arg (to_ : T.t) =
  let from : T.t = V.get_type arg in
  let convert op arg ~to_ = emit_ins t (I.convert op ~arg ~to_) in
  let gc_ptrtoint arg =
    call_llvm_intrinsic t "oxcaml.gc.ptrtoint" [arg] T.i64
  in
  let gc_inttoptr arg =
    call_llvm_intrinsic t "oxcaml.gc.inttoptr" [arg] T.val_ptr
  in
  let is_gc_ptr typ = T.equal typ T.val_ptr in
  if T.equal from to_
  then arg
  else
    match from, to_ with
    | Ptr _, Int { width_in_bits } ->
      if is_gc_ptr from
      then
        let int = gc_ptrtoint arg in
        if width_in_bits = 64 then int else convert Trunc int ~to_
      else convert Ptrtoint arg ~to_
    | Int { width_in_bits }, Ptr _ ->
      if is_gc_ptr to_ && width_in_bits = 64 && not (V.is_constant arg)
      then gc_inttoptr arg
      else convert Inttoptr arg ~to_
    | Ptr _, Ptr _ ->
      if is_gc_ptr from
      then convert Inttoptr (gc_ptrtoint arg) ~to_
      else if is_gc_ptr to_ && not (V.is_constant arg)
      then
        (* E.g. a pointer to a static block moved to a [Val] register. RS4GC
           does not support address space casts. *)
        gc_inttoptr (convert Ptrtoint arg ~to_:T.i64)
      else convert Addrspacecast arg ~to_
    | (Int _ | Float | Double | Vector _), (Int _ | Float | Double | Vector _)
      ->
      convert Bitcast arg ~to_
    | ( ( Int _ | Ptr _ | Float | Double | Vector _ | Struct _ | Packed_struct _
        | Array _ | Label | Token | Metadata ),
        _ ) ->
      fail_msg ~name:"cast" "unexpected types: %a, %a" T.pp_t from T.pp_t to_

let cast_to_ptr t arg =
  if T.is_ptr (V.get_type arg) then arg else cast t arg T.ptr

let do_offset ?(int_type = T.i64) t arg res_type offset =
  if offset = 0
  then cast t arg res_type
  else if T.is_ptr (V.get_type arg)
  then
    (* avoid a cast for offsets *)
    let ptr =
      emit_ins t
        (I.getelementptr ~base_type:T.i8 ~base_ptr:arg
           ~indices:[V.of_int offset])
    in
    cast t ptr res_type
  else
    let base = cast t arg int_type in
    let offset_val =
      emit_ins t (I.binary Add ~arg1:base ~arg2:(V.of_int offset))
    in
    cast t offset_val res_type

let load_domainstate_addr ?ds_loc ?(offset = 0) t ds_field =
  let typ = T.ptr in
  let ds =
    match ds_loc with
    | None -> emit_ins t (I.load ~ptr:domainstate_ptr ~typ:T.i64)
    | Some ds_loc -> ds_loc
  in
  let offset = offset + (Domainstate.idx_of_field ds_field * Arch.size_addr) in
  do_offset t ds typ offset

let slot_ptr t (slot : Slot.t) =
  match slot with
  | Alloca ptr -> ptr
  | Domain_state { offset } ->
    load_domainstate_addr ~offset t Domain_extra_params

let load_reg_to_temp ?typ t reg =
  let slot = Fun_info.slot (get_fun_info t) reg in
  let reg_typ = T.of_reg reg in
  let typ = Option.value typ ~default:reg_typ in
  let loaded = emit_ins t (I.load ~ptr:(slot_ptr t slot) ~typ:reg_typ) in
  cast t loaded typ

let store_into_reg t reg to_store =
  let slot = Fun_info.slot (get_fun_info t) reg in
  let to_store = cast t to_store (T.of_reg reg) in
  emit_ins_no_res t (I.store ~ptr:(slot_ptr t slot) ~to_store)

let load_address t addr_mode base typ =
  let offset = Arch.addressing_displacement_for_llvmize addr_mode in
  do_offset t base typ offset

let load_address_from_reg t addr_mode reg =
  let base = load_reg_to_temp t reg in
  load_address t addr_mode base (V.get_type base)

let assemble_struct t root_type vals_to_insert =
  let insert cur_struct (indices, to_insert) =
    emit_ins t (I.insertvalue ~aggregate:cur_struct ~indices ~to_insert)
  in
  let init = V.poison root_type in
  List.fold_left insert init vals_to_insert

let extract_struct t root_struct indices_to_extract =
  List.map
    (fun indices -> emit_ins t (I.extractvalue ~aggregate:root_struct ~indices))
    indices_to_extract

(* Helpers for calls *)

let prepare_call_args t args =
  List.map (fun ptr -> emit_ins t (I.load ~ptr ~typ:T.i64)) runtime_regs @ args

let prepare_call_args_from_regs t regs =
  prepare_call_args t (List.map (load_reg_to_temp t) regs)

let extract_call_res t call_res_struct num_res_values =
  (* Runtime regs *)
  let runtime_reg_indices = List.mapi (fun i _ -> [0; i]) runtime_regs in
  let extracted_values = extract_struct t call_res_struct runtime_reg_indices in
  List.iter2
    (fun ptr to_store -> emit_ins_no_res t (I.store ~ptr ~to_store))
    runtime_regs extracted_values;
  (* Actual return values *)
  let res_value_indices = List.init num_res_values (fun i -> [1; i]) in
  extract_struct t call_res_struct res_value_indices

let extract_call_res_into_regs t call_res_struct res_regs =
  let vals = extract_call_res t call_res_struct (List.length res_regs) in
  List.iter2 (store_into_reg t) res_regs vals

let assemble_return t res_type values =
  let runtime_values =
    List.mapi
      (fun i ptr -> [0; i], emit_ins t (I.load ~ptr ~typ:T.i64))
      runtime_regs
  in
  let actual_values = List.mapi (fun i v -> [1; i], v) values in
  assemble_struct t res_type (runtime_values @ actual_values)

(* Helpers for exceptions *)

let get_trap_block t label = Fun_info.trap_block (get_fun_info t) label

let landing_pad t label =
  let lp =
    emit_ins t
      (I.landingpad
         (T.Struct
            [ T.val_ptr (* exn bucket, normally in rax *);
              T.i64 (* domainstate ptr, normally in r14 *);
              T.i64 (* allocation ptr, normally in r15 *) ]))
  in
  call_llvm_intrinsic_no_res t "lifetime.end.p0"
    [V.of_int 16; get_trap_block t label];
  let exn_bucket = emit_ins t (I.extractvalue ~aggregate:lp ~indices:[0]) in
  let alloc = emit_ins t (I.extractvalue ~aggregate:lp ~indices:[1]) in
  let ds = emit_ins t (I.extractvalue ~aggregate:lp ~indices:[2]) in
  emit_ins_no_res t (I.store ~ptr:allocation_ptr ~to_store:alloc);
  emit_ins_no_res t (I.store ~ptr:domainstate_ptr ~to_store:ds);
  (* subsequent code will use the [Reg.t] containing the exn bucket *)
  if Fun_info.has_slot (get_fun_info t) Proc.loc_exn_bucket
  then store_into_reg t Proc.loc_exn_bucket exn_bucket;
  emit_ins_no_res t (I.br (V.of_label label))

(* if [exn_handler] is [Some label], emits an [invoke] unwinding to [label].
   Emits a plain [call] otherwise. *)
let call_or_invoke t ~(tail : I.tail) ~exn_handler ~func ~args ~res_type ~attrs
    ~cc =
  let emit op =
    match res_type with
    | None ->
      emit_ins_no_res t op;
      None
    | Some _ -> Some (emit_ins t op)
  in
  match exn_handler, tail with
  | None, _ -> emit (I.call ~func ~args ~res_type ~attrs ~cc ~tail ())
  | Some _, Musttail ->
    fail_msg ~name:"call_or_invoke" "a tail call can't be an invoke"
  | Some label, (Notail | May_tail) ->
    let normal = V.of_label (Cmm.new_label ()) in
    let unwind = V.of_label (Cmm.new_label ()) in
    (* RS4GC duplicates a landing pad if multiple invokes unwind to it (since
       the values live at every call is different, meaning the relocations might
       be different). This means before each invoke, the handler code pointer in
       the trap block must be rewritten to point to the landing pad copy
       corresponding to the invoke. Our patched LLVM handles this for us, and
       this operand bundle is how we tell it where the trap block is. *)
    (* CR-someday yusumez: Test if having such duplicates causes significant
       enough issues. *)
    let bundles : I.operand_bundle list =
      [{ tag = "oxcaml-trap"; inputs = [get_trap_block t label] }]
    in
    let res =
      emit
        (I.invoke ~bundles ~func ~args ~res_type ~attrs ~cc ~normal ~unwind ())
    in
    emit_label t unwind;
    landing_pad t label;
    emit_label t normal;
    res

(* Prepare and extract arguments following the OCaml calling convention in LLVM,
   handling the threading of runtime registers. *)
let call_simple ?(attrs = []) ?exn_handler ~cc t name args res_types =
  let args = prepare_call_args t args in
  let res_type = Some (make_ret_type res_types) in
  let func = LL.Ident.global name in
  let res =
    call_or_invoke t ~tail:Notail ~exn_handler ~func ~args ~res_type ~attrs ~cc
    |> Option.get
  in
  extract_call_res t res (List.length res_types)

(* We use statepoint IDs to smuggle information to the frametable printer in
   LLVM as a 32-bit integer.

   * The least significant bit is set for calls to [caml_call_gc].

   * The other bits are [0] if the descriptor carries nothing else, or [index +
   1] where the [index] is an entry in the module's [oxcaml.frame_info]
   metadata. Each entry lists the number of blocks allocated by the call and
   their lengths in words, as in the descriptors of the native backend (see
   [Emitaux.emit_frames]). *)
let statepoint_id_attr t (frame : Emitaux.frame_debuginfo) : LL.Fn_attr.t =
  let alloc, lengths =
    match frame with
    | Dbg_other _ | Dbg_raise _ -> false, []
    | Dbg_alloc alloc_info ->
      (* Empty for polls *)
      true, List.map (fun Cmm.{ alloc_words; _ } -> alloc_words) alloc_info
  in
  let index =
    match lengths with
    | [] -> 0
    | _ :: _ ->
      t.frame_info_rev <- lengths :: t.frame_info_rev;
      t.num_frame_info <- t.num_frame_info + 1;
      t.num_frame_info
  in
  fail_if_not ~msg:"too many frame descriptors" "statepoint_id_attr"
    (index < 1 lsl 30);
  Statepoint_id ((index lsl 1) lor if alloc then 1 else 0)

(* Other miscellaneous stuff... *)

let reject_addr_regs (regs : Reg.t array) msg =
  if Array.exists (fun (reg : Reg.t) -> Cmm.is_addr reg.typ) regs
  then fail_msg ~name:"reject_addr_regs" "%s" msg

let br_label t label = emit_ins_no_res t (I.br (V.of_label label))

(* Terminator instructions *)

let int_comp t cond (i : _ Cfg.instruction) ~imm =
  let typ = T.i64 in
  let cond = I.icmp_cond_of_ocaml cond in
  match imm with
  | None ->
    let arg1 = load_reg_to_temp ~typ t i.arg.(0) in
    let arg2 = load_reg_to_temp ~typ t i.arg.(1) in
    emit_ins t (I.icmp cond ~arg1 ~arg2)
  | Some n ->
    let arg1 = load_reg_to_temp ~typ t i.arg.(0) in
    let arg2 = V.of_int ~typ n in
    emit_ins t (I.icmp cond ~arg1 ~arg2)

let float_comp t cond (i : _ Cfg.instruction) typ =
  let cond = I.fcmp_cond_of_ocaml cond in
  let arg1 = load_reg_to_temp ~typ t i.arg.(0) in
  let arg2 = load_reg_to_temp ~typ t i.arg.(1) in
  emit_ins t (I.fcmp cond ~arg1 ~arg2)

let odd_test t (i : _ Cfg.instruction) =
  let arg = load_reg_to_temp ~typ:T.i64 t i.arg.(0) in
  emit_ins t (I.convert Trunc ~arg ~to_:T.i1)

let test t (op : Operation.test) (i : _ Cfg.instruction) =
  match op with
  | Itruetest -> int_comp t Cne i ~imm:(Some 0)
  | Ifalsetest -> int_comp t Ceq i ~imm:(Some 0)
  | Iinttest int_comp_op -> int_comp t int_comp_op i ~imm:None
  | Iinttest_imm (int_comp_op, imm) -> int_comp t int_comp_op i ~imm:(Some imm)
  | Ifloattest (width, float_comp_op) ->
    let typ = T.of_float_width width in
    float_comp t float_comp_op i typ
  | Ioddtest -> odd_test t i
  | Ieventest ->
    let is_odd = odd_test t i in
    emit_ins t (I.binary Xor ~arg1:is_odd ~arg2:(V.of_int ~typ:T.i1 1))

let call t ~(tail : I.tail) ~exn_handler (i : Cfg.terminator Cfg.instruction)
    (op : Cfg.func_call_operation) =
  let args_begin, args_end =
    (* [Indirect] has the function in i.arg.(0) *)
    match op with
    | Direct _ -> 0, Array.length i.arg
    | Indirect _ -> 1, Array.length i.arg - 1
  in
  let arg_regs = Array.sub i.arg args_begin args_end |> reg_list_for_call in
  let args = prepare_call_args_from_regs t arg_regs in
  (let func =
     match op with
     | Direct { sym_name; sym_global = _; sym_type = _ } -> sym_name
     | Indirect _ -> "An indirect call"
   in
   reject_stack_results ~func i.res);
  let res_regs = reg_list_for_call i.res in
  let res_type =
    (* This will always be [Some] *)
    match tail with
    | Musttail -> E.get_res_type (get_fun_info t).emitter
    | Notail | May_tail -> Some (make_ret_type (List.map T.of_reg res_regs))
  in
  let func =
    match op with
    | Direct { sym_name; sym_global = _; sym_type = _ } ->
      add_referenced_symbol t sym_name;
      LL.Ident.global sym_name
    | Indirect _ -> load_reg_to_temp ~typ:T.ptr t i.arg.(0) |> V.get_ident_exn
  in
  let attrs : LL.Fn_attr.t list =
    match tail with
    | Musttail ->
      (* Tail calls leave the frame, so they have no frame descriptor *)
      [Statepoint_id 0]
    | Notail | May_tail -> [statepoint_id_attr t (Dbg_other i.dbg)]
  in
  let res =
    call_or_invoke t ~tail ~exn_handler ~func ~args ~res_type ~attrs ~cc:Oxcaml
    |> Option.get
  in
  match tail with
  | Musttail -> emit_ins_no_res t (I.ret res)
  | Notail | May_tail -> extract_call_res_into_regs t res res_regs

let return t (i : Cfg.terminator Cfg.instruction) =
  let res_regs = reg_list_for_call i.arg in
  let res_type = E.get_res_type (get_fun_info t).emitter |> Option.get in
  (* Note: type information is not propagated to the backend for functions that
     never return, like [raise], so there might be type mismatches. If that is
     the case, this point is unreachable. *)
  let res_type_elems =
    Option.bind (T.extract_struct res_type [1]) T.get_struct_elements
    |> Option.get
  in
  (* The result registers of a function that never returns (e.g. one ending in a
     raise) need not match its signature: that return is unreachable, so it
     traps instead of returning ill-typed values. *)
  let castable reg typ =
    let from = T.of_reg reg in
    let is_scalar typ = T.is_int typ || T.is_ptr typ in
    T.equal from typ || (is_scalar from && is_scalar typ)
  in
  if
    List.length res_type_elems <> List.length res_regs
    || not (List.for_all2 castable res_regs res_type_elems)
  then (
    call_llvm_intrinsic_no_res t "trap" [];
    emit_ins_no_res t I.unreachable)
  else
    let res_values =
      List.map2
        (fun reg typ -> load_reg_to_temp ~typ t reg)
        res_regs res_type_elems
    in
    let res = assemble_return t res_type res_values in
    emit_ins_no_res t (I.ret res)

(* Registers are slots indexed by [Reg.t], but the arguments of a self tail call
   can be in different [Reg.t]s than the parameters at the same locations (e.g.
   with an [Int] instead of a [Val] type). *)
let tailcall_self_args t (i : Cfg.terminator Cfg.instruction) =
  Array.iter
    (fun (param : Reg.t) ->
      match
        Array.find_opt
          (fun (arg : Reg.t) ->
            Reg.same_loc arg param && not (Reg.same arg param))
          i.arg
      with
      | Some arg -> store_into_reg t param (load_reg_to_temp t arg)
      | None -> ())
    (get_fun_info t).params

let extcall_args t ~(ty_args : Cmm.exttype list) (arg_regs : Reg.t list) =
  let arg (reg : Reg.t) = reg.loc, load_reg_to_temp t reg in
  let rec fuse (ty_args : Cmm.exttype list) (regs : Reg.t list) =
    match ty_args, regs with
    | [], regs -> List.map arg regs
    | XFat_pointer :: ty_args, base :: offset :: regs ->
      (* Fat ptrs are lowered to one argument [base + offset] with the location
         of its base (see [Proc.unix_loc_external_arguments_fat]) *)
      let base_ptr = load_reg_to_temp t base in
      let offset = load_reg_to_temp ~typ:T.i64 t offset in
      let ptr =
        emit_ins t (I.getelementptr ~base_type:T.i8 ~base_ptr ~indices:[offset])
      in
      (base.loc, ptr) :: fuse ty_args regs
    | (XDummy_int | XDummy_float) :: ty_args, regs -> fuse ty_args regs
    | ( ( XInt | XInt8 | XInt16 | XInt32 | XInt64 | XFloat | XFloat32 | XVec128
        | XVec256 | XVec512 | XMask )
        :: ty_args,
        reg :: regs ) ->
      let first = arg reg in
      first :: fuse ty_args regs
    | XFat_pointer :: _, ([] | [_])
    | ( ( XInt | XInt8 | XInt16 | XInt32 | XInt64 | XFloat | XFloat32 | XVec128
        | XVec256 | XVec512 | XMask )
        :: _,
        [] ) ->
      fail_msg ~name:"extcall_args" "arguments do not match"
  in
  fuse ty_args arg_regs

let extcall t ~exn_handler (i : Cfg.terminator Cfg.instruction) ~func_symbol
    ~alloc ~ty_args ~stack_ofs ~stack_align =
  let func_ptr = V.of_symbol func_symbol in
  let make_ocaml_c_call ~cc caml_c_call_symbol args res_types =
    add_referenced_symbol t caml_c_call_symbol;
    add_referenced_symbol t func_symbol;
    call_simple ?exn_handler
      ~attrs:[statepoint_id_attr t (Dbg_other i.dbg)]
      ~cc t caml_c_call_symbol args res_types
  in
  let call_func args res_types =
    if stack_ofs > 0
    then (
      (* [caml_c_call_stack_args] copies the stack arguments to the C stack from
         the memory delimited by two pointers, which is a buffer in the
         frame. *)
      let stack_args_alloca =
        (* must be [Some] since this buffer gets allocated before any cfg
           instruction is translated. *)
        Option.get (get_fun_info t).extcall_stack_args_buffer
      in
      (* Determine which ones to pass directly and which ones via stack *)
      let stack_args, direct_args =
        List.partition_map
          (fun ((loc : Reg.location), arg) : _ Either.t ->
            match loc with
            | Stack (Outgoing n) -> Left (n, arg)
            | Stack (Local _ | Incoming _ | Domainstate _) | Unknown | Reg _ ->
              Right arg)
          args
      in
      (* Fill up the slots *)
      List.iter
        (fun (n, arg) ->
          (* Stack arguments are not GC roots of this frame. *)
          let arg =
            if T.is_ptr (V.get_type arg) then cast t arg T.i64 else arg
          in
          let slot =
            emit_ins t
              (I.getelementptr ~base_type:T.i8 ~base_ptr:stack_args_alloca
                 ~indices:[V.of_int n])
          in
          emit_ins_no_res t (I.store ~ptr:slot ~to_store:arg))
        stack_args;
      (* Prepare direct args + special values for [caml_c_call_stack_args] *)
      let stack_args_begin =
        emit_ins t (I.convert Ptrtoint ~arg:stack_args_alloca ~to_:T.i64)
      in
      let stack_args_end =
        emit_ins t
          (I.binary Add ~arg1:stack_args_begin ~arg2:(V.of_int stack_ofs))
      in
      let args = [func_ptr; stack_args_begin; stack_args_end] @ direct_args in
      let caml_c_call_stack_args =
        "caml_c_call_stack_args"
        ^
        match (stack_align : Cmm.stack_align) with
        | Align_16 -> ""
        | Align_32 -> "_avx"
        | Align_64 -> "_avx512"
      in
      let res_vals =
        make_ocaml_c_call ~cc:Oxcaml_c_call_stack_args caml_c_call_stack_args
          args res_types
      in
      res_vals)
    else if alloc
    then
      make_ocaml_c_call ~cc:Oxcaml_c_call "caml_c_call"
        (func_ptr :: List.map snd args)
        res_types
    else (
      add_referenced_symbol t func_symbol;
      let res =
        call_or_invoke t ~tail:Notail ~exn_handler
          ~func:(LL.Ident.global func_symbol)
          ~args:(List.map snd args) ~res_type:(Some (Struct res_types))
          ~attrs:[Gc_leaf_function] ~cc:Default
        |> Option.get
      in
      extract_struct t res (List.mapi (fun i _ -> [i]) res_types))
  in
  let args = extcall_args t ~ty_args (reg_list_for_call i.arg) in
  let res_regs = reg_list_for_call i.res in
  let res_types = List.map T.of_reg res_regs in
  let res_values = call_func args res_types in
  List.iter2 (store_into_reg t) res_regs res_values

let raise_ t ~exn_handler (i : Cfg.terminator Cfg.instruction)
    (raise_kind : Lambda.raise_kind) =
  let call_raise raise_fn_name =
    let exn_bucket = load_reg_to_temp t i.arg.(0) in
    add_referenced_symbol t raise_fn_name;
    call_simple ?exn_handler
      ~attrs:[statepoint_id_attr t (Dbg_raise i.dbg)]
      ~cc:Oxcaml t raise_fn_name [exn_bucket] []
    |> ignore
  in
  (match raise_kind with
  | Raise_notrace ->
    let ds = emit_ins t (I.load ~ptr:domainstate_ptr ~typ:T.i64) in
    let alloc = emit_ins t (I.load ~ptr:allocation_ptr ~typ:T.i64) in
    let exn_bucket = load_reg_to_temp ~typ:T.val_ptr t i.arg.(0) in
    let exn_handler_offset =
      Domainstate.idx_of_field Domain_exn_handler * Arch.size_addr
    in
    let args = [ds; alloc; exn_bucket; V.of_int exn_handler_offset] in
    let func =
      declare_llvm_intrinsic t "x86.oxcaml.raise.notrace.p1" args None
    in
    call_or_invoke t ~tail:Notail ~exn_handler ~func ~args ~res_type:None
      ~attrs:[] ~cc:Default
    |> ignore
  | Raise_regular ->
    let backtrace_pos = load_domainstate_addr t Domain_backtrace_pos in
    emit_ins_no_res t (I.store ~ptr:backtrace_pos ~to_store:(V.of_int 0));
    call_raise "caml_raise_exn"
  | Raise_reraise -> call_raise "caml_reraise_exn");
  emit_ins_no_res t I.unreachable

(* [exn_handler] is the handler of the exceptions raised by [i], if in this
   function. *)
let emit_terminator t ~exn_handler (i : Cfg.terminator Cfg.instruction) =
  emit_comment t "%a" F.pp_dbg_instr_terminator i;
  match i.desc with
  | Never -> fail "terminator.Never"
  | Always lbl -> br_label t lbl
  | Parity_test { ifso; ifnot } ->
    (* ifso -> even / ifnot -> odd, so labels are flipped *)
    let cond = odd_test t i in
    emit_ins_no_res t
      (I.br_cond ~cond ~ifso:(V.of_label ifnot) ~ifnot:(V.of_label ifso))
  | Truth_test { ifso; ifnot } ->
    let cond = test t Itruetest i in
    emit_ins_no_res t
      (I.br_cond ~cond ~ifso:(V.of_label ifso) ~ifnot:(V.of_label ifnot))
  | Return -> return t i
  | Int_test { lt; eq; gt; is_signed; imm } ->
    let open struct
      type comp =
        | Lt
        | Gt
    end in
    let make_comp (comp : comp) : Cmm.integer_comparison =
      match is_signed, comp with
      | Signed, Lt -> Clt
      | Signed, Gt -> Cgt
      | Unsigned, Lt -> Cult
      | Unsigned, Gt -> Cugt
    in
    let lt = V.of_label lt in
    let eq = V.of_label eq in
    let gt = V.of_label gt in
    let ge = Cmm.new_label () |> V.of_label in
    let is_lt = int_comp t (make_comp Lt) i ~imm in
    emit_ins_no_res t (I.br_cond ~cond:is_lt ~ifso:lt ~ifnot:ge);
    emit_label t ge;
    let is_gt = int_comp t (make_comp Gt) i ~imm in
    emit_ins_no_res t (I.br_cond ~cond:is_gt ~ifso:gt ~ifnot:eq)
  | Float_test { width; lt; eq; gt; uo } ->
    let typ = T.of_float_width width in
    let lt = V.of_label lt in
    let eq = V.of_label eq in
    let gt = V.of_label gt in
    let uo = V.of_label uo in
    let ge = V.of_label (Cmm.new_label ()) in
    let eq_or_uo = V.of_label (Cmm.new_label ()) in
    let is_lt = float_comp t Cmm.CFlt i typ in
    emit_ins_no_res t (I.br_cond ~cond:is_lt ~ifso:lt ~ifnot:ge);
    emit_label t ge;
    let is_gt = float_comp t Cmm.CFgt i typ in
    emit_ins_no_res t (I.br_cond ~cond:is_gt ~ifso:gt ~ifnot:eq_or_uo);
    emit_label t eq_or_uo;
    let is_eq = float_comp t Cmm.CFeq i typ in
    emit_ins_no_res t (I.br_cond ~cond:is_eq ~ifso:eq ~ifnot:uo)
  | Switch labels ->
    let discr = load_reg_to_temp ~typ:T.i64 t i.arg.(0) in
    let default = V.of_label (Cmm.new_label ()) in
    let branches =
      List.mapi
        (fun i label : I.switch_branch ->
          { index = V.of_int i; label = V.of_label label })
        (Array.to_list labels)
    in
    emit_ins_no_res t (I.switch ~discr ~default ~branches);
    (* note: [Switch] does not take a default label, as switches are assumed to
       be exhaustive. Since it is mandatory in LLVM, we will use a label with an
       [unreachable] instruction for every instance of this instruction. *)
    emit_label t default;
    emit_ins_no_res t I.unreachable
  | Raise raise_kind -> raise_ t ~exn_handler i raise_kind
  | Call { op; label_after } ->
    reject_addr_regs i.arg "call";
    call t ~tail:Notail ~exn_handler i op;
    br_label t label_after
  | Tailcall_self { destination } ->
    tailcall_self_args t i;
    br_label t destination
  | Tailcall_func op ->
    reject_addr_regs i.arg "tailcall func";
    call t ~tail:Musttail ~exn_handler:None i op
  | Call_no_return op ->
    reject_addr_regs i.arg "call no return";
    call t ~tail:Notail ~exn_handler i op;
    emit_ins_no_res t I.unreachable
  | External_call_no_return
      { func_symbol; alloc; ty_args; stack_ofs; stack_align; _ } ->
    extcall t ~exn_handler i ~func_symbol ~alloc ~ty_args ~stack_ofs
      ~stack_align;
    emit_ins_no_res t I.unreachable
  | Prim { op; label_after } -> (
    reject_addr_regs i.arg "prim";
    match op with
    | Probe _ -> not_implemented_terminator ~msg:"probe" i
    | External { func_symbol; alloc; ty_args; stack_ofs; stack_align; _ } ->
      extcall t ~exn_handler i ~func_symbol ~alloc ~ty_args ~stack_ofs
        ~stack_align;
      br_label t label_after)
  | Invalid { message = _; stack_ofs; stack_align; label_after = _ } ->
    extcall t ~exn_handler i ~func_symbol:Cmm.caml_flambda2_invalid ~alloc:false
      ~ty_args:[] ~stack_ofs ~stack_align;
    emit_ins_no_res t I.unreachable

(* Basic instructions *)

let int_op t (i : Cfg.basic Cfg.instruction) (op : Operation.integer_operation)
    ~imm =
  let do_binary op =
    let typ = T.i64 in
    reject_addr_regs i.res "int_op";
    let arg1 = load_reg_to_temp ~typ t i.arg.(0) in
    let arg2 =
      match imm with
      | None -> load_reg_to_temp ~typ t i.arg.(1)
      | Some n -> V.of_int ~typ n
    in
    emit_ins t (I.binary op ~arg1 ~arg2)
  in
  (* Out-of-range shift counts give poison in LLVM, but an unspecified result in
     OCaml. Here, we only use their low bits (like the hardware). *)
  let do_shift op =
    let typ = T.i64 in
    reject_addr_regs i.res "int_op";
    let arg1 = load_reg_to_temp ~typ t i.arg.(0) in
    let arg2 =
      match imm with
      | None ->
        let count = load_reg_to_temp ~typ t i.arg.(1) in
        emit_ins t (I.binary And ~arg1:count ~arg2:(V.of_int ~typ 63))
      | Some n -> V.of_int ~typ (n land 63)
    in
    emit_ins t (I.binary op ~arg1 ~arg2)
  in
  let do_unary_intrinsic_extra_args op_name extra_args =
    let typ = T.i64 in
    let arg = load_reg_to_temp ~typ t i.arg.(0) in
    call_llvm_intrinsic t
      (op_name ^ "." ^ T.to_string typ)
      ([arg] @ extra_args) typ
  in
  let do_unary_intrinsic op_name = do_unary_intrinsic_extra_args op_name [] in
  let do_gep ~negate_arg =
    (* An address computed from an integer is not a GC pointer. *)
    let base_ptr =
      let base = load_reg_to_temp t i.arg.(0) in
      if T.is_ptr (V.get_type base) then base else cast t base T.ptr
    in
    let offset =
      match imm with
      | None ->
        let temp = load_reg_to_temp ~typ:T.i64 t i.arg.(1) in
        if negate_arg
        then emit_ins t (I.binary Sub ~arg1:(V.of_int 0) ~arg2:temp)
        else temp
      | Some n -> V.of_int ~typ:T.i64 (if negate_arg then -n else n)
    in
    emit_ins t (I.getelementptr ~base_type:T.i8 ~base_ptr ~indices:[offset])
  in
  let do_imulh ~signed =
    (* Assuming operands are i64 *)
    let arg1 = load_reg_to_temp ~typ:T.i64 t i.arg.(0) in
    let arg2 =
      match imm with
      | None -> load_reg_to_temp ~typ:T.i64 t i.arg.(1)
      | Some n -> V.of_int n
    in
    (* Extend args to i128 *)
    let extend_value arg =
      let ext_op = if signed then I.Sext else I.Zext in
      emit_ins t (I.convert ext_op ~arg ~to_:T.i128)
    in
    let arg1 = extend_value arg1 in
    let arg2 = extend_value arg2 in
    (* Multiply as i128 *)
    let res_ext = emit_ins t (I.binary Mul ~arg1 ~arg2) in
    (* Shift the bits we care about *)
    let shifted =
      emit_ins t (I.binary Lshr ~arg1:res_ext ~arg2:(V.of_int ~typ:T.i128 64))
    in
    emit_ins t (I.convert Trunc ~arg:shifted ~to_:T.i64)
  in
  (* Derived pointers and addresses into out-of-heap data (e.g. of bigarrays)
     are offsets from their base. *)
  let is_address (reg : Reg.t) =
    match reg.typ with
    | Addr | Out_of_heap_data_pointer -> true
    | Val | Int | Float | Vec128 | Vec256 | Vec512 | Mask | Float32 | Valx2
    | Static_block | Code_pointer ->
      false
  in
  let res =
    match op with
    | Iadd ->
      if is_address i.res.(0) then do_gep ~negate_arg:false else do_binary Add
    | Isub ->
      if is_address i.res.(0) then do_gep ~negate_arg:true else do_binary Sub
    | Imul -> do_binary Mul
    | Imulh { signed } -> do_imulh ~signed
    | Idiv { signed = true } -> do_binary Sdiv
    | Idiv { signed = false } -> do_binary Udiv
    | Imod { signed = true } -> do_binary Srem
    | Imod { signed = false } -> do_binary Urem
    | Iand -> do_binary And
    | Ior -> do_binary Or
    | Ixor -> do_binary Xor
    | Inot ->
      reject_addr_regs i.res "int_op";
      let arg1 = load_reg_to_temp ~typ:T.i64 t i.arg.(0) in
      emit_ins t (I.binary Xor ~arg1 ~arg2:(V.of_int ~typ:T.i64 (-1)))
    | Ilsl -> do_shift Shl
    | Ilsr -> do_shift Lshr
    | Iasr -> do_shift Ashr
    | Icomp comp ->
      let bool_res = int_comp t comp i ~imm in
      (* convert i1 -> i64 *)
      emit_ins t (I.convert Zext ~arg:bool_res ~to_:T.i64)
    (* ctlz and cttz have a second optional argument that indicates whether 0 is
       poison or not. We pass false to match OCaml's behaviour. *)
    | Iclz -> do_unary_intrinsic_extra_args "ctlz" [V.of_int ~typ:T.i1 0]
    | Ictz -> do_unary_intrinsic_extra_args "cttz" [V.of_int ~typ:T.i1 0]
    | Ipopcnt -> do_unary_intrinsic "ctpop"
  in
  store_into_reg t i.res.(0) res

let float_op t (i : Cfg.basic Cfg.instruction) (width : Cmm.float_width)
    (op : Operation.float_operation) =
  let typ = T.of_float_width width in
  let do_binary op =
    let arg1 = load_reg_to_temp ~typ t i.arg.(0) in
    let arg2 = load_reg_to_temp ~typ t i.arg.(1) in
    emit_ins t (I.binary op ~arg1 ~arg2)
  in
  let do_unary_intrinsic op_name =
    let arg = load_reg_to_temp ~typ t i.arg.(0) in
    call_llvm_intrinsic t (op_name ^ "." ^ T.to_string typ) [arg] typ
  in
  let res =
    match op with
    | Iaddf -> do_binary Fadd
    | Isubf -> do_binary Fsub
    | Imulf -> do_binary Fmul
    | Idivf -> do_binary Fdiv
    | Inegf ->
      let arg = load_reg_to_temp ~typ t i.arg.(0) in
      emit_ins t (I.unary Fneg ~arg)
    | Iabsf -> do_unary_intrinsic "fabs"
    | Icompf comp ->
      let bool_res = float_comp t comp i typ in
      (* convert i1 -> i64 *)
      emit_ins t (I.convert Zext ~arg:bool_res ~to_:T.i64)
  in
  store_into_reg t i.res.(0) res

let int128_op _t (i : Cfg.basic Cfg.instruction)
    (op : Operation.int128_operation) =
  (* CR-soon mslater for gyorsh: implement these in llvm intrinsics *)
  match op with
  | Iadd128 -> not_implemented_basic ~msg:"Iadd128" i
  | Isub128 -> not_implemented_basic ~msg:"Isub128" i
  | Imul64 { signed = _ } -> not_implemented_basic ~msg:"Imul64" i

(* CR yusumez: add a generic Cfg instruction for bswap *)
let bswap t (i : Cfg.basic Cfg.instruction) (bitwidth : Arch.bswap_bitwidth) =
  let typ =
    match bitwidth with
    | Sixteen -> T.i16
    | Thirtytwo -> T.i32
    | Sixtyfour -> T.i64
  in
  let do_trunc arg =
    if T.equal typ (V.get_type arg)
    then arg
    else emit_ins t (I.convert Trunc ~arg ~to_:typ)
  in
  let do_zext arg =
    if T.equal typ T.i64
    then arg
    else emit_ins t (I.convert Zext ~arg ~to_:T.i64)
  in
  let arg = load_reg_to_temp t i.arg.(0) in
  let trunced = do_trunc arg in
  let bswapped =
    call_llvm_intrinsic t ("bswap." ^ T.to_string typ) [trunced] typ
  in
  let zexted = do_zext bswapped in
  store_into_reg t i.res.(0) zexted

(* CR yusumez: Make [Illvm_intrinsic] contain the LLVM intrinsic name and
   necessary types (as passed to [do_intrinsic_call]). This means
   [Cfg_selection] will be responsible for all the arch-specific handling, while
   this function can stay generic *)
let intrinsic t (i : Cfg.basic Cfg.instruction) intrinsic_name =
  let do_conv arg (to_ : T.t) =
    let from : T.t = V.get_type arg in
    (* CR yusumez: I really don't like the -fragile-match... *)
    match[@warning "-fragile-match"] from, to_ with
    | _ when T.equal from to_ -> arg
    | Double, Vector { num_of_elems = _; elem_type = Double } ->
      emit_ins t
        (I.insertelement ~vector:(V.poison to_) ~index:(V.of_int 0)
           ~to_insert:arg)
    | Vector { num_of_elems = _; elem_type = Double }, Double ->
      emit_ins t (I.extractelement ~vector:arg ~index:(V.of_int 0))
    | Int { width_in_bits = 64 }, Int { width_in_bits = 32 } ->
      emit_ins t (I.convert Trunc ~arg ~to_)
    | _ ->
      fail_msg ~name:"intrinsic" "unexpected reg types in do_conv: %a -> %a"
        T.pp_t from T.pp_t to_
  in
  let do_intrinsic_call name arg_types res_type =
    (* Sometimes, we get unit arguments for intrinsics with no arguments. We use
       [map2_prefix] to ignore them. *)
    let args, _ =
      List.map2_prefix
        (fun arg_type reg ->
          let temp = load_reg_to_temp t reg in
          do_conv temp arg_type)
        arg_types (Array.to_list i.arg)
    in
    let res = call_llvm_intrinsic t name args res_type in
    let conved_res = do_conv res (T.of_reg i.res.(0)) in
    store_into_reg t i.res.(0) conved_res
  in
  (* Intrinsics must not allocate on the OCaml heap. See
     [Arch.operation_allocates]. *)
  match intrinsic_name with
  | "caml_sse2_float64_min" ->
    do_intrinsic_call "x86.sse2.min.sd" [T.doublex2; T.doublex2] T.doublex2
  | "caml_sse2_float64_max" ->
    do_intrinsic_call "x86.sse2.max.sd" [T.doublex2; T.doublex2] T.doublex2
  | "caml_rdtsc_unboxed" -> do_intrinsic_call "readcyclecounter" [] T.i64
  | "caml_rdpmc_unboxed" -> do_intrinsic_call "x86.rdpmc" [T.i32] T.i64
  | _ -> not_implemented_basic ~msg:"specific intrinsic" i

let specific t (i : Cfg.basic Cfg.instruction) (op : Arch.specific_operation) =
  match[@warning "-fragile-match"] op with
  | Ibswap { bitwidth } -> bswap t i bitwidth
  | Illvm_intrinsic intrinsic_name -> intrinsic t i intrinsic_name
  | _ -> not_implemented_basic ~msg:"specific" i

(* CR yusumez: Implement atomic operations properly, since the current
   implementation is most likely incorrect. Check how the C++ memory model (or
   whatever LLVM supports the closest to ours) matches with OCaml's (memory.c is
   a nice place to start) *)
let atomic t (i : Cfg.basic Cfg.instruction) (op : Cmm.atomic_op) ~size ~addr =
  let ptr_arg_idx =
    match op with
    | Compare_set -> 2
    | Fetch_and_add -> 1
    | Add | Sub | Land | Lor | Lxor -> 1
    | Exchange -> 1
    | Compare_exchange -> 2
  in
  let typ =
    match (size : Cmm.atomic_bitwidth) with
    | Thirtytwo -> T.i32
    | Sixtyfour | Word_int | Word_val -> T.i64
  in
  let arg = load_reg_to_temp ~typ t i.arg.(ptr_arg_idx - 1) in
  let ptr = load_address_from_reg t addr i.arg.(ptr_arg_idx) |> cast_to_ptr t in
  let do_atomicrmw ?(set_res = false) op =
    let res = emit_ins t (I.atomicrmw op ~ptr ~arg) in
    if set_res then store_into_reg t i.res.(0) res
  in
  let do_cmpxchg () =
    let compare_with = load_reg_to_temp ~typ t i.arg.(0) in
    let res = emit_ins t (I.cmpxchg ~ptr ~compare_with ~set_if_equal:arg) in
    match extract_struct t res [[0] (* loaded *); [1] (* success *)] with
    | [loaded; success] -> loaded, success
    | [] | _ :: _ -> fail "atomic.do_cmpxchg"
  in
  match op with
  | Fetch_and_add -> do_atomicrmw ~set_res:true Atomicrmw_add
  | Add -> do_atomicrmw Atomicrmw_add
  | Sub -> do_atomicrmw Atomicrmw_sub
  | Land -> do_atomicrmw Atomicrmw_and
  | Lor -> do_atomicrmw Atomicrmw_or
  | Lxor -> do_atomicrmw Atomicrmw_xor
  | Exchange -> do_atomicrmw ~set_res:true Atomicrmw_xchg
  | Compare_set ->
    let _, success = do_cmpxchg () in
    (* convert i1 -> i64 *)
    let res = emit_ins t (I.convert Zext ~arg:success ~to_:typ) in
    store_into_reg t i.res.(0) res
  | Compare_exchange ->
    let loaded, success = do_cmpxchg () in
    let orig = load_reg_to_temp ~typ t i.res.(0) in
    let selected =
      emit_ins t (I.select ~cond:success ~ifso:orig ~ifnot:loaded)
    in
    store_into_reg t i.res.(0) selected

(* Words are accessed with the type of the register, as the chunk does not say
   whether the word is a value: e.g. selection uses [Word_val] for the
   initialising stores of all registers. An integer must never become a GC
   pointer. *)
let word_type (reg : Reg.t) ~default =
  match reg.typ with
  | Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer ->
    T.of_reg reg
  | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask | Valx2 -> default

let load t (i : Cfg.basic Cfg.instruction) (memory_chunk : Cmm.memory_chunk)
    (addr_mode : Arch.addressing_mode) =
  let ptr = load_address_from_reg t addr_mode i.arg.(0) |> cast_to_ptr t in
  let load typ = emit_ins t (I.load ~ptr ~typ) in
  let basic typ = store_into_reg t i.res.(0) (load typ) in
  let extend op ~from ~to_ =
    let loaded = load from in
    let extended = emit_ins t (I.convert op ~arg:loaded ~to_) in
    store_into_reg t i.res.(0) extended
  in
  match memory_chunk with
  | Word_int -> basic (word_type i.res.(0) ~default:T.i64)
  | Word_static_block | Word_code_pointer | Word_out_of_heap_data_pointer ->
    basic (word_type i.res.(0) ~default:T.ptr)
  | Word_val -> basic (word_type i.res.(0) ~default:T.val_ptr)
  | Byte_unsigned -> extend Zext ~from:T.i8 ~to_:T.i64
  | Byte_signed -> extend Sext ~from:T.i8 ~to_:T.i64
  | Sixteen_unsigned -> extend Zext ~from:T.i16 ~to_:T.i64
  | Sixteen_signed -> extend Sext ~from:T.i16 ~to_:T.i64
  | Thirtytwo_unsigned -> extend Zext ~from:T.i32 ~to_:T.i64
  | Thirtytwo_signed -> extend Sext ~from:T.i32 ~to_:T.i64
  | Single { reg = Float32 } -> basic T.float
  | Double -> basic T.double
  | Single { reg = Float64 } -> extend Fpext ~from:T.float ~to_:T.double
  | Word_mask -> not_implemented_basic ~msg:"load mask" i
  | Onetwentyeight_unaligned | Onetwentyeight_aligned | Twofiftysix_unaligned
  | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ->
    not_implemented_basic ~msg:"load vector" i

let store t (i : Cfg.basic Cfg.instruction) (memory_chunk : Cmm.memory_chunk)
    (addr_mode : Arch.addressing_mode) =
  let ptr = load_address_from_reg t addr_mode i.arg.(1) |> cast_to_ptr t in
  let store to_store = emit_ins_no_res t (I.store ~ptr ~to_store) in
  let basic typ = store (load_reg_to_temp ~typ t i.arg.(0)) in
  let trunc ?typ op to_ =
    let arg = load_reg_to_temp ?typ t i.arg.(0) in
    store (emit_ins t (I.convert op ~arg ~to_))
  in
  (* The low bits of the register, which may be a pointer (e.g. the Addr result
     of the counter increment of -afl-instrument) *)
  let low_bits to_ = trunc ~typ:T.i64 Trunc to_ in
  match memory_chunk with
  | Word_int -> basic (word_type i.arg.(0) ~default:T.i64)
  | Word_static_block | Word_code_pointer | Word_out_of_heap_data_pointer ->
    basic (word_type i.arg.(0) ~default:T.ptr)
  | Word_val -> basic (word_type i.arg.(0) ~default:T.val_ptr)
  | Byte_unsigned | Byte_signed -> low_bits T.i8
  | Sixteen_unsigned | Sixteen_signed -> low_bits T.i16
  | Thirtytwo_signed | Thirtytwo_unsigned -> low_bits T.i32
  | Single { reg = Float32 } -> basic T.float
  | Double -> basic T.double
  | Single { reg = Float64 } -> trunc Fptrunc T.float
  | Word_mask -> not_implemented_basic ~msg:"store mask" i
  | Onetwentyeight_unaligned | Onetwentyeight_aligned | Twofiftysix_unaligned
  | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ->
    not_implemented_basic ~msg:"store vector" i

(* The [Oxcaml_alloc] calling convention preserves XMM0-15, so we call the
   variants of these runtime functions that save them: the unsuffixed ones save
   no SIMD registers. LLVM saves wider or other vector registers itself. *)
let caml_call_gc = "caml_call_gc_sse"

let caml_call_local_realloc = "caml_call_local_realloc_sse"

let local_alloc t (i : Cfg.basic Cfg.instruction) num_bytes =
  (* Make space on the local stack *)
  let local_sp_ptr = load_domainstate_addr t Domain_local_sp in
  let local_sp = emit_ins t (I.load ~ptr:local_sp_ptr ~typ:T.i64) in
  let new_local_sp =
    emit_ins t (I.binary Sub ~arg1:local_sp ~arg2:(V.of_int num_bytes))
  in
  emit_ins_no_res t (I.store ~ptr:local_sp_ptr ~to_store:new_local_sp);
  (* Check if new_local_sp exceeds local_limit *)
  let local_limit_ptr = load_domainstate_addr t Domain_local_limit in
  let local_limit = emit_ins t (I.load ~ptr:local_limit_ptr ~typ:T.i64) in
  let skip_realloc =
    emit_ins t (I.icmp Isle ~arg1:local_limit ~arg2:new_local_sp)
  in
  (* Let LLVM know calling realloc isn't likely *)
  let skip_realloc_expect =
    call_llvm_intrinsic t "expect.i1" [skip_realloc; V.of_int ~typ:T.i1 1] T.i1
  in
  (* Branch appropriately *)
  let call_realloc = V.of_label (Cmm.new_label ()) in
  let after_realloc = V.of_label (Cmm.new_label ()) in
  emit_ins_no_res t
    (I.br_cond ~cond:skip_realloc_expect ~ifso:after_realloc ~ifnot:call_realloc);
  (* Call realloc *)
  emit_label t call_realloc;
  add_referenced_symbol t caml_call_local_realloc;
  call_simple ~attrs:[Gc_leaf_function; Cold] ~cc:Oxcaml_alloc t
    caml_call_local_realloc [] []
  |> ignore;
  emit_ins_no_res t (I.br after_realloc);
  (* After alloc *)
  emit_label t after_realloc;
  let local_top_ptr = load_domainstate_addr t Domain_local_top in
  let local_top = emit_ins t (I.load ~ptr:local_top_ptr ~typ:T.i64) in
  (* Calculate the address of the object on the local stack *)
  let new_local_sp_addr =
    emit_ins t (I.binary Add ~arg1:new_local_sp ~arg2:local_top)
  in
  (* Skip the header word *)
  let res = do_offset t new_local_sp_addr T.val_ptr 8 in
  store_into_reg t i.res.(0) res

(* Calls the GC if the allocation pointer is below the limit of the minor heap,
   which is also how signals and other domains interrupt OCaml code. Polls pass
   no allocations. *)
let call_gc_if_below_limit t alloc_info =
  let alloc_ptr = emit_ins t (I.load ~ptr:allocation_ptr ~typ:T.i64) in
  let domain_young_limit =
    let ptr = load_domainstate_addr t Domain_young_limit in
    emit_ins t (I.load ~ptr ~typ:T.i64)
  in
  let skip_gc =
    emit_ins t (I.icmp Iule ~arg1:domain_young_limit ~arg2:alloc_ptr)
  in
  (* Let LLVM know calling GC isn't likely *)
  let skip_gc_expect =
    call_llvm_intrinsic t "expect.i1" [skip_gc; V.of_int ~typ:T.i1 1] T.i1
  in
  (* Branch appropriately *)
  let call_gc = V.of_label (Cmm.new_label ()) in
  let after_gc = V.of_label (Cmm.new_label ()) in
  emit_ins_no_res t
    (I.br_cond ~cond:skip_gc_expect ~ifso:after_gc ~ifnot:call_gc);
  (* Call GC *)
  emit_label t call_gc;
  add_referenced_symbol t caml_call_gc;
  call_simple
    ~attrs:[statepoint_id_attr t (Dbg_alloc alloc_info); Cold]
    ~cc:Oxcaml_alloc t caml_call_gc [] []
  |> ignore;
  emit_ins_no_res t (I.br after_gc);
  (* After GC *)
  emit_label t after_gc

let heap_alloc t (i : Cfg.basic Cfg.instruction) num_bytes alloc_info =
  (* Make space on the minor heap *)
  let alloc_ptr = emit_ins t (I.load ~ptr:allocation_ptr ~typ:T.i64) in
  let new_alloc_ptr =
    emit_ins t (I.binary Sub ~arg1:alloc_ptr ~arg2:(V.of_int num_bytes))
  in
  emit_ins_no_res t (I.store ~ptr:allocation_ptr ~to_store:new_alloc_ptr);
  call_gc_if_below_limit t alloc_info;
  (* Load alloc ptr again since GC call might have changed it *)
  let alloc_ptr = emit_ins t (I.load ~ptr:allocation_ptr ~typ:T.i64) in
  (* Skip the header word *)
  let res = do_offset t alloc_ptr T.val_ptr 8 in
  store_into_reg t i.res.(0) res

let basic_op t (i : Cfg.basic Cfg.instruction) (op : Operation.t) =
  match op with
  | Move -> load_reg_to_temp t i.arg.(0) |> store_into_reg t i.res.(0)
  | Opaque ->
    let temp = load_reg_to_temp t i.arg.(0) in
    let opaque_temp =
      emit_ins t
        (I.inline_asm ~asm:"" ~constraints:"=r,0" ~args:[temp]
           ~res_type:(Some (V.get_type temp))
           ~sideeffect:false)
    in
    store_into_reg t i.res.(0) opaque_temp
  | Const_int n -> store_into_reg t i.res.(0) (V.of_nativeint n)
  | Const_symbol { sym_name; sym_global = _; sym_type = _ } ->
    add_referenced_symbol t sym_name;
    store_into_reg t i.res.(0) (V.of_symbol sym_name)
  | Const_float32 bits -> store_into_reg t i.res.(0) (V.of_float32_bits bits)
  | Const_float bits -> store_into_reg t i.res.(0) (V.of_float64_bits bits)
  | Const_vec128 _ | Const_vec256 _ | Const_vec512 _ | Const_mask _ ->
    not_implemented_basic ~msg:"const_vec" i
  (* CR yusumez: What do we do with mutability / is_atomic / is_modify? *)
  | Load { memory_chunk; addressing_mode; mutability = _; is_atomic = _ } ->
    load t i memory_chunk addressing_mode
  | Store (memory_chunk, addressing_mode, _is_modify) ->
    store t i memory_chunk addressing_mode
  | Intop op -> int_op t i op ~imm:None
  | Int128op op -> int128_op t i op
  | Intop_imm (op, n) -> int_op t i op ~imm:(Some n)
  | Floatop (width, op) -> float_op t i width op
  | Begin_region ->
    let local_sp_ptr = load_domainstate_addr t Domain_local_sp in
    let local_sp = emit_ins t (I.load ~ptr:local_sp_ptr ~typ:T.i64) in
    store_into_reg t i.res.(0) local_sp
  | End_region ->
    let local_sp_ptr = load_domainstate_addr t Domain_local_sp in
    let saved_local_sp = load_reg_to_temp t i.arg.(0) in
    emit_ins_no_res t (I.store ~ptr:local_sp_ptr ~to_store:saved_local_sp)
  | Alloc { bytes; dbginfo = _; mode = Local } -> local_alloc t i bytes
  | Alloc { bytes; dbginfo; mode = Heap } -> heap_alloc t i bytes dbginfo
  | Csel test_op ->
    let typ = T.of_reg i.res.(0) in
    let len = Array.length i.arg in
    let ifso = load_reg_to_temp ~typ t i.arg.(len - 2) in
    let ifnot = load_reg_to_temp ~typ t i.arg.(len - 1) in
    let cond = test t test_op i in
    let res = emit_ins t (I.select ~cond ~ifso ~ifnot) in
    store_into_reg t i.res.(0) res
  | Static_cast cast_op -> (
    let do_conv op ~from ~to_ =
      let arg = load_reg_to_temp ~typ:from t i.arg.(0) in
      let converted = emit_ins t (I.convert op ~arg ~to_) in
      store_into_reg t i.res.(0) converted
    in
    match cast_op with
    | Float_of_int64 width ->
      do_conv Sitofp ~from:T.i64 ~to_:(T.of_float_width width)
    | Int64_of_float width ->
      (* Out-of-range floats give poison in LLVM, but an unspecified result in
         OCaml. *)
      let arg = load_reg_to_temp ~typ:(T.of_float_width width) t i.arg.(0) in
      let converted = emit_ins t (I.convert Fptosi ~arg ~to_:T.i64) in
      store_into_reg t i.res.(0) (emit_ins t (I.unary Freeze ~arg:converted))
    | Float_of_float32 -> do_conv Fpext ~from:T.float ~to_:T.double
    | Float32_of_float -> do_conv Fptrunc ~from:T.double ~to_:T.float
    | V128_of_scalar _ | Scalar_of_v128 _ | V256_of_scalar _ | Scalar_of_v256 _
    | V512_of_scalar _ | Scalar_of_v512 _ ->
      not_implemented_basic ~msg:"static cast" i)
  | Reinterpret_cast cast_op -> (
    (* [bitcast] converts between types of the same size only, and not between
       integers and pointers. The argument is loaded with the type that the cast
       reads, whatever the type of its register. *)
    let load typ = load_reg_to_temp ~typ t i.arg.(0) in
    let convert op arg ~to_ = emit_ins t (I.convert op ~arg ~to_) in
    let store res = store_into_reg t i.res.(0) res in
    match cast_op with
    | Int64_of_value | Int64_of_pointer | Value_of_int64 ->
      (* [store_into_reg] converts between integers and pointers. *)
      store (load_reg_to_temp t i.arg.(0))
    | Float_of_int64 -> store (convert Bitcast (load T.i64) ~to_:T.double)
    | Int64_of_float -> store (convert Bitcast (load T.double) ~to_:T.i64)
    | Float32_of_int32 ->
      let bits = convert Trunc (load T.i64) ~to_:T.i32 in
      store (convert Bitcast bits ~to_:T.float)
    | Int32_of_float32 ->
      let bits = convert Bitcast (load T.float) ~to_:T.i32 in
      store (convert Zext bits ~to_:T.i64)
    | Float_of_float32 ->
      let bits = convert Bitcast (load T.float) ~to_:T.i32 in
      let bits = convert Zext bits ~to_:T.i64 in
      store (convert Bitcast bits ~to_:T.double)
    | Float32_of_float ->
      let bits = convert Bitcast (load T.double) ~to_:T.i64 in
      let bits = convert Trunc bits ~to_:T.i32 in
      store (convert Bitcast bits ~to_:T.float)
    | V128_of_vec _ | V256_of_vec _ | V512_of_vec _ ->
      not_implemented_basic ~msg:"vector reinterpret cast" i
    | Mask_of_int64 | Int64_of_mask ->
      not_implemented_basic ~msg:"mask reinterpret cast" i)
  | Specific op -> specific t i op
  | Intop_atomic { op; size; addr } -> atomic t i op ~size ~addr
  | Pause -> call_llvm_intrinsic_no_res t "x86.sse2.pause" []
  | Trace_pc_guard_gate | Trace_pc_guard _ ->
    Misc.fatal_error
      "Llvmize: -gated-trace-pc-guard is not supported with \
       -experimental-llvm-backend"
  | Dls_get ->
    let dls_state_ptr = load_domainstate_addr t Domain_dls_state in
    let dls_state = emit_ins t (I.load ~ptr:dls_state_ptr ~typ:T.i64) in
    store_into_reg t i.res.(0) dls_state
  | Tls_get ->
    let tls_state_ptr = load_domainstate_addr t Domain_tls_state in
    let tls_state = emit_ins t (I.load ~ptr:tls_state_ptr ~typ:T.i64) in
    store_into_reg t i.res.(0) tls_state
  | Domain_index ->
    let domain_id_ptr = load_domainstate_addr t Domain_id in
    let domain_id = emit_ins t (I.load ~ptr:domain_id_ptr ~typ:T.i64) in
    store_into_reg t i.res.(0) domain_id
  | Thread_self_id ->
    let thread_id_ptr = load_domainstate_addr t Domain_thread_id in
    let thread_id = emit_ins t (I.load ~ptr:thread_id_ptr ~typ:T.i64) in
    store_into_reg t i.res.(0) thread_id
  | Poll -> call_gc_if_below_limit t []
  | Stackoffset _ -> () (* C stack arguments are in a static buffer *)
  | Spill | Reload -> not_implemented_basic ~msg:"spill / reload" i
  | Probe_is_enabled _ | Name_for_debugger _ -> not_implemented_basic i

let emit_basic t (i : Cfg.basic Cfg.instruction) =
  emit_comment t "%a" F.pp_dbg_instr_basic i;
  match i.desc with
  | Op op -> basic_op t i op
  | Prologue | Epilogue | Reloadretaddr -> () (* LLVM handles these for us *)
  | Stack_check { max_frame_size_bytes } ->
    (* Large frames are probed when stack checks are disabled, so they cannot
       step over the stack's guard page; llvmize does not emit the probes. *)
    fail_msg "stack probes for large frame (%d bytes) not supported"
      max_frame_size_bytes
  | Poptrap { lbl_handler } ->
    let exn_handler_ptr = load_domainstate_addr t Domain_exn_handler in
    let trap_block = get_trap_block t lbl_handler in
    let prev_trap = emit_ins t (I.load ~ptr:trap_block ~typ:T.i64) in
    emit_ins_no_res t (I.store ~ptr:exn_handler_ptr ~to_store:prev_trap);
    call_llvm_intrinsic_no_res t "lifetime.end.p0" [V.of_int 16; trap_block]
  | Pushtrap { lbl_handler } ->
    let exn_handler_ptr = load_domainstate_addr t Domain_exn_handler in
    let trap_block = get_trap_block t lbl_handler in
    let prev_trap = emit_ins t (I.load ~ptr:exn_handler_ptr ~typ:T.i64) in
    (* A trap block is only live between its [Pushtrap] and its [Poptrap] or the
       landing pads of its handler (raises pop it), so that LLVM can share its
       stack slot with other values. *)
    call_llvm_intrinsic_no_res t "lifetime.start.p0" [V.of_int 16; trap_block];
    emit_ins_no_res t (I.store ~ptr:trap_block ~to_store:prev_trap);
    emit_ins_no_res t (I.store ~ptr:exn_handler_ptr ~to_store:trap_block)

(* Cfg translation entry *)

let collect_body_regs cfg =
  Cfg.fold_blocks cfg
    ~f:(fun _ block regs ->
      let body_regs =
        DLL.fold_left block.body
          ~f:(fun regs (instr : Cfg.basic Cfg.instruction) ->
            Reg.add_set_array regs (Array.append instr.res instr.arg))
          ~init:Reg.Set.empty
      in
      let terminator_regs =
        Array.append block.terminator.res block.terminator.arg
      in
      Reg.add_set_array body_regs terminator_regs |> Reg.Set.union regs)
    ~init:Reg.Set.empty

let reg_listed_in_signature (reg : Reg.t) =
  match reg.loc with
  | Reg _ | Stack (Incoming _) -> true
  | Stack (Domainstate _ | Outgoing _ | Local _) -> false
  | Unknown -> fail "reg_listed_in_signature"

let fun_attrs codegen_options : LL.Fn_attr.t list =
  let gc_attrs : LL.Fn_attr.t list =
    [Gc gc_name; Frame_pointer Config.with_frame_pointers]
  in
  (* Flambda has already inlined what it wanted to. *)
  let inline_attrs : LL.Fn_attr.t list = [Noinline] in
  let codegen_attrs =
    List.concat_map
      (fun opt : LL.Fn_attr.t list ->
        match (opt : Cfg.codegen_option) with
        | Cfg.Cold -> [Cold; Noinline]
        | Reduce_code_size | No_CSE | Use_linscan_regalloc | Use_regalloc _
        | Use_regalloc_param _ | Assume_zero_alloc _ | Check_zero_alloc _ ->
          [] (* CR yusumez: Do these require any attributes? *))
      codegen_options
  in
  gc_attrs @ inline_attrs @ codegen_attrs |> List.sort_uniq LL.Fn_attr.compare

(* Returns argument registers listed in the signature *)
let prepare_fun_info t (cfg : Cfg.t) =
  let { Cfg.blocks = _;
        entry_label = _;
        fun_name;
        fun_args;
        fun_codegen_options;
        fun_dbg;
        fun_contains_calls = _ (* not used at this point *);
        fun_num_stack_slots = _ (* only available after regalloc *);
        fun_frame_required = _ (* only available after prologue insertion *);
        fun_prologue_required = _ (* only available after prologue insertion *);
        fun_poll = _ (* not needed after poll insertion *);
        next_instruction_id = _;
        fun_ret_type;
        fun_phantom_lets = _;
        allowed_to_be_irreducible = _;
        register_locations_are_set = _
      } =
    cfg
  in
  let has_try =
    Cfg.fold_blocks cfg
      ~f:(fun _ block acc -> acc || block.is_trap_handler)
      ~init:false
  in
  let arg_regs =
    Array.to_list fun_args |> List.filter reg_listed_in_signature
  in
  let arg_types = List.map T.of_reg arg_regs |> make_arg_types in
  let res_type = filter_ds_and_make_ret_type ~fun_name fun_ret_type in
  let attrs = fun_attrs fun_codegen_options in
  let personality = if has_try then Some personality else None in
  if has_try then t.uses_personality <- true;
  let emitter =
    E.create ?personality ~name:fun_name ~args:arg_types ~res:(Some res_type)
      ~cc:Oxcaml ~attrs ~dbg:fun_dbg ~private_:false ()
  in
  reset_fun_info t emitter ~params:fun_args;
  arg_regs

(* Trap blocks are static allocas, so that LLVM can restore the stack pointer at
   landing pads from their position. *)
let alloca_trap_blocks t (cfg : Cfg.t) =
  Cfg.iter_blocks cfg ~f:(fun label block ->
      if block.is_trap_handler
      then
        let trap_block =
          emit_ins t (I.alloca T.(Array { num_of_elems = 2; elem_type = i64 }))
        in
        Label.Tbl.add (get_fun_info t).trap_blocks label trap_block)

(* The buffer for the stack arguments of C calls, which is as large as the
   largest of them. *)
let alloca_extcall_stack_args_buffer t (cfg : Cfg.t) =
  let size =
    Cfg.fold_blocks cfg ~init:0 ~f:(fun _ (block : Cfg.basic_block) size ->
        match block.terminator.desc with
        | Prim { op = External { stack_ofs; _ }; _ }
        | External_call_no_return { stack_ofs; _ }
        | Invalid { stack_ofs; _ } ->
          Int.max size stack_ofs
        | Prim { op = Probe _; _ }
        | Never | Always _ | Parity_test _ | Truth_test _ | Float_test _
        | Int_test _ | Switch _ | Return | Raise _ | Tailcall_self _
        | Tailcall_func _ | Call_no_return _ | Call _ ->
          size)
  in
  if size > 0
  then
    let typ = T.Array { num_of_elems = size / 8; elem_type = T.i64 } in
    (get_fun_info t).extcall_stack_args_buffer
      <- Some (emit_ins t (I.alloca typ))

(* Emits [alloca]'s in the entry block for all [Reg.t]s in [cfg] and runtime
   registers, and records them as the slots of the registers. [arg_values] are
   all values listed in the signature in LLVM IR (including runtime registers).
   [arg_regs] are the [Reg.t]s corresponding to those present in the argument
   list.

   Our [Cfg.t] is not always in SSA form, and pinned registers also break SSA.
   Because of this, all [Reg.t]s and runtime registere are accessed through
   loads and stores to pointers returned by [alloca] instructions. These will
   then get optimised by LLVM as part of the mem2reg pass.

   Note that arguments not passed in registers (e.g. in Domainstate) will point
   to that block of memory instead of being allocated on the stack for
   uniformity. *)
let alloca_regs t (cfg : Cfg.t) arg_values arg_regs =
  let alloca_runtime_reg ~runtime_reg_ident ~arg_value =
    let alloca'ed =
      emit_ins ~res_ident:runtime_reg_ident t (I.alloca (V.get_type arg_value))
    in
    emit_ins_no_res t (I.store ~ptr:alloca'ed ~to_store:arg_value)
  in
  let alloca_reg ?init (reg : Reg.t) =
    match reg.loc with
    (* Arguments on the stack, outgoing (of calls) or incoming (parameters of
       this function), are LLVM arguments that the calling convention puts in
       the same slots as the native backend, so we treat them as normal
       temporaries. *)
    | Unknown | Reg _ | Stack (Outgoing _ | Incoming _) -> (
      let alloca'd =
        emit_ins
          ~comment:
            (F.asprintf "%a"
               (fun ppf reg -> F.pp_comment ppf "%a" Printreg.reg reg)
               reg)
          t
          (I.alloca (T.of_reg reg))
      in
      Fun_info.add_slot (get_fun_info t) reg (Alloca alloca'd);
      match init with
      | None -> () (* Don't initialise *)
      | Some value -> store_into_reg t reg value)
    | Stack (Domainstate offset) ->
      Fun_info.add_slot (get_fun_info t) reg (Domain_state { offset })
    | Stack (Local _) ->
      fail_msg ~name:"alloca_regs" "unexpected register location"
  in
  (* First handle values passed from the arguments *)
  let open struct
    type arg =
      | Register of Reg.t
      | Runtime_ident of LL.Ident.t
  end in
  (* Runtime registers come first (since the rest might reference them) *)
  let args =
    List.map (fun ident -> Runtime_ident ident) runtime_reg_idents
    @ List.map (fun reg -> Register reg) arg_regs
  in
  (try
     List.iter2
       (fun arg_reg arg_value ->
         match arg_reg with
         | Register reg -> alloca_reg ~init:arg_value reg
         | Runtime_ident ident ->
           alloca_runtime_reg ~runtime_reg_ident:ident ~arg_value)
       args arg_values
   with _ ->
     fail_msg ~name:"alloca_regs" "argument count mismatch %d %d"
       (List.length args) (List.length arg_values));
  (* Handle remaining registers in the body *)
  let body_regs =
    let all_body_regs = collect_body_regs cfg in
    Reg.Set.diff all_body_regs (Reg.Set.of_list arg_regs)
  in
  Reg.Set.iter (fun reg -> alloca_reg reg) body_regs;
  alloca_extcall_stack_args_buffer t cfg;
  alloca_trap_blocks t cfg;
  (* Jump to entry block *)
  emit_ins_no_res t (I.br (V.of_label cfg.entry_label))

let emit_block t (cfg : Cfg.t) label =
  let block = Label.Tbl.find cfg.blocks label in
  emit_label t (V.of_label label);
  DLL.iter block.body ~f:(emit_basic t);
  emit_terminator t ~exn_handler:block.exn block.terminator

let cfg (cl : CL.t) =
  let t = get_current_compilation_unit "cfg" in
  let layout = CL.layout cl in
  let cfg = CL.cfg cl in
  reject_addr_regs cfg.fun_args "fun args";
  let arg_regs = prepare_fun_info t cfg in
  let arg_values = E.get_args_as_values (get_fun_info t).emitter in
  alloca_regs t cfg arg_values arg_regs;
  DLL.iter ~f:(emit_block t cfg) layout;
  add_defined_symbol t cfg.fun_name;
  complete_func_def t

(* Data declarations *)

(* A Cmm data list is emitted as a single block of back-to-back items without
   padding (like how [Emit] does it). Symbols are then aliases into the
   block. *)
module Data_block = struct
  type t =
    { size : int;
      align : int;
      items_rev : LL.Value.t list;
      symbols_rev : (Cmm.symbol * int) list (* With their offsets *)
    }

  let empty =
    { size = 0; align = Arch.size_addr; items_rev = []; symbols_rev = [] }

  let add_value t ~size value =
    { t with size = t.size + size; items_rev = value :: t.items_rev }

  let zeros size =
    V.zeroinitializer (T.Array { num_of_elems = size; elem_type = T.i8 })

  let add_words t words =
    List.fold_left
      (fun t word -> add_value t ~size:8 (V.imm T.i64 (Int64.to_string word)))
      t words

  let add_item t (d : Cmm.data_item) =
    match d with
    | Cdefine_symbol sym ->
      { t with symbols_rev = (sym, t.size) :: t.symbols_rev }
    | Cint n -> add_value t ~size:8 (V.of_nativeint ~typ:T.i64 n)
    | Cint8 n -> add_value t ~size:1 (V.of_int ~typ:T.i8 n)
    | Cint16 n -> add_value t ~size:2 (V.of_int ~typ:T.i16 n)
    | Cint32 n -> add_value t ~size:4 (V.of_nativeint ~typ:T.i32 n)
    | Csingle bits -> add_value t ~size:4 (V.of_float32_bits bits)
    | Cdouble f -> add_value t ~size:8 (V.of_float ~typ:T.double f)
    | Csymbol_address { sym_name; sym_global = _; sym_type = _ } ->
      add_value t ~size:8 (V.of_symbol sym_name)
    | Csymbol_offset ({ sym_name; sym_global = _; sym_type = _ }, offset) ->
      add_value t ~size:8 (V.symbol_offset sym_name offset)
    | Cstring s -> add_value t ~size:(String.length s) (V.of_string_constant s)
    | Cskip size -> add_value t ~size (zeros size)
    | Calign align ->
      let t = { t with align = Int.max t.align align } in
      let padding = (align - (t.size mod align)) mod align in
      if padding = 0 then t else add_value t ~size:padding (zeros padding)
    | Cvec128 { word0; word1 } -> add_words t [word0; word1]
    | Cvec256 { word0; word1; word2; word3 } ->
      add_words t [word0; word1; word2; word3]
    | Cvec512 { word0; word1; word2; word3; word4; word5; word6; word7 } ->
      add_words t [word0; word1; word2; word3; word4; word5; word6; word7]

  let of_items items = List.fold_left add_item empty items

  let aliases t ~block =
    (* Native doesn't emit a size for symbols, so they end up defaulting to size
       0. *)
    let typ = T.Array { num_of_elems = 0; elem_type = T.i8 } in
    List.rev_map
      (fun ((sym : Cmm.symbol), offset) ->
        let linkage : LL.Linkage.t =
          match sym.sym_global with Local -> Private | Global -> External
        in
        LL.Data.alias ~name:sym.sym_name ~linkage ~aliasee:block ~offset ~typ)
      t.symbols_rev

  let to_data t ~block =
    let value = V.packed_struct_constant (List.rev t.items_rev) in
    LL.Data.global ~name:block ~linkage:Private ~section:(Some ".data")
      ~align:(Some t.align) value
    :: aliases t ~block
end

let fresh_block_name =
  let idx = ref 0 in
  fun () ->
    let module_name =
      Compilation_unit.(
        Current_unit.get_cu_or_dummy () |> name |> Name.to_string)
    in
    let res = Format.asprintf "data.%s.%d" module_name !idx in
    incr idx;
    res

let data (ds : Cmm.data_item list) =
  let t = get_current_compilation_unit "data" in
  let block = Data_block.of_items ds in
  List.iter
    (fun (d : Cmm.data_item) ->
      match d with
      | Cdefine_symbol { sym_name; sym_global = _; sym_type = _ } ->
        add_defined_symbol t sym_name
      | Csymbol_address { sym_name; sym_global = _; sym_type = _ }
      | Csymbol_offset ({ sym_name; sym_global = _; sym_type = _ }, _) ->
        add_referenced_symbol t sym_name
      | Cint8 _ | Cint16 _ | Cint32 _ | Cint _ | Csingle _ | Cdouble _
      | Cvec128 _ | Cvec256 _ | Cvec512 _ | Cstring _ | Cskip _ | Calign _ ->
        ())
    ds;
  Data_block.to_data block ~block:(fresh_block_name ())
  |> List.iter (add_data_def t)

(* Wrapping up loose ends *)

(* Declare mentioned but not declared data items as extern *)
let declare_data t =
  String.Set.diff t.referenced_symbols t.defined_symbols
  |> String.Set.iter (fun sym -> add_data_def t (LL.Data.external_ sym))

(* Interface with the rest of the compiler *)

(* The target must match [target_triple] and [data_layout]. *)
let check_target () =
  let supported =
    match Target_system.architecture (), Target_system.system () with
    | X86_64, Linux -> true
    | ( (IA32 | X86_64 | ARM | AArch64 | POWER | Z | Riscv),
        ( Linux | Windows _ | MacOS_like | FreeBSD | NetBSD | OpenBSD
        | Generic_BSD | Solaris | Dragonfly | GNU | BeOS | Unknown ) ) ->
      false
  in
  if not supported then raise (Error Unsupported_target)

let init ~output_prefix ~ppf_dump =
  check_target ();
  fail_if_not ~msg:"stack checks not supported" "init" Config.no_stack_checks;
  fail_if_not ~msg:"-internal-assembler not supported" "init"
    (not !Emitaux.binary_backend_available);
  current_compilation_unit := Some (create ~output_prefix ~ppf_dump)

let close_out () =
  (* CR yusumez: Functions and data are only printed in [end_assembly], so an
     exception raised before that leaves no IR to look at. With -keep-llvmir,
     write them as they are translated, so the file shows where compilation
     stopped. *)
  current_compilation_unit := None

let open_out ~asm_filename ~obj_filename =
  let t = get_current_compilation_unit "open_out" in
  t.asm_filename <- Some asm_filename;
  t.obj_filename <- obj_filename

let llvm_tool name =
  match !Oxcaml_flags.llvm_path with
  | None -> name
  | Some dir -> Filename.concat dir name

let run_command args = Ccomp.command (String.concat " " args)

(* CR yusumez: Experiment with the opt/llc pipeline + flags. *)

let opt_pipeline () =
  (* Pre-RS4GC passes run in the abstract model where GC pointers never move. *)
  String.concat ","
    (["default<O3>"; "rewrite-statepoints-for-gc"]
    @
    (* Check that no GC pointer is used after a safepoint without being
       relocated. This is disabled by default since it's too slow on some large
       and/or pathological cases *)
    if !Oxcaml_flags.llvm_verify_safepoints
    then ["function(verify<safepoint-ir>)"]
    else [])

let opt_output_is_text () =
  !Oxcaml_flags.keep_llvmir || !Oxcaml_flags.dump_llvmir

let run_opt ~input_filename ~output_filename =
  run_command
    ([Filename.quote (llvm_tool "opt")]
    (* Output bytecode if we don't have to keep the textual IR around *)
    @ (if opt_output_is_text () then ["-S"] else [])
    @ [ (* O3's unroller also unrolls loops containing calls, which copies
           statepoints and exacerbates spills. We set it to O2's default. *)
        "-unroll-threshold-aggressive=150";
        Printf.sprintf "-passes='%s'" (opt_pipeline ());
        (* User flags override ours since they appear later. *)
        !Oxcaml_flags.llvm_opt_flags;
        "-o";
        Filename.quote output_filename;
        Filename.quote input_filename ])

type llc_output =
  | Asm of string
  | Obj of string

let run_llc ~input_filename ~(output : llc_output) =
  let relocation_model =
    if !Clflags.pic_code
    then "-relocation-model=pic"
    else "-relocation-model=static"
  in
  let output =
    match output with
    | Asm asm_filename -> ["-o"; Filename.quote asm_filename]
    | Obj obj_filename -> ["-filetype=obj"; "-o"; Filename.quote obj_filename]
  in
  run_command
    ([ Filename.quote (llvm_tool "llc");
       "-O3";
       (* opt already verified its output *)
       "-disable-verify";
       (* GC pointers live across statepoints (at calls and invokes) are lowered
          to virtual registers, which the register allocator spills once and
          reloads where used, like the native backend. By default, every one of
          them is stored and reloaded around each statepoint. *)
       "-max-registers-for-gc-values=1000";
       "-use-registers-for-gc-values-in-landing-pad";
       (* keep cold functions in code_{begin,end} *)
       "-profile-guided-section-prefix=false";
       relocation_model;
       !Oxcaml_flags.llvm_llc_flags ]
    @ output
    @ [Filename.quote input_filename])

(* [-keep-llvmir] keeps the IR next to the output. Otherwise, a temporary file
   avoids clobbering a file of the user's. *)
let llvmir_filename t =
  if !Oxcaml_flags.keep_llvmir
  then t.output_prefix ^ ".ll"
  else Filename.temp_file "oxcaml_llvmize_llvmir" ".ll"

let opt_llvmir_filename ~llvmir_filename =
  llvmir_filename ^ if opt_output_is_text () then ".opt.ll" else ".opt.bc"

let compile_llvmir t ~llvmir_filename =
  match t.asm_filename with
  | None -> 0
  | Some asm_filename ->
    let opt_llvmir_filename = opt_llvmir_filename ~llvmir_filename in
    let ret =
      run_opt ~input_filename:llvmir_filename
        ~output_filename:opt_llvmir_filename
    in
    if ret <> 0
    then ret
    else
      let output : llc_output =
        match t.obj_filename with
        | Some obj_filename -> Obj obj_filename
        | None -> Asm asm_filename
      in
      run_llc ~input_filename:opt_llvmir_filename ~output

let dump_llvmir ~llvmir_filename ~message t =
  let ic = In_channel.open_text llvmir_filename in
  let contents = In_channel.input_all ic in
  Format.fprintf t.ppf_dump "\n*** %s\n\n%s" message contents;
  In_channel.close ic

let dump_llvmir_after_llvmize t ~llvmir_filename =
  dump_llvmir ~llvmir_filename ~message:"After llvmize" t

let dump_llvmir_after_opt t ~llvmir_filename =
  let opt_llvmir_filename = opt_llvmir_filename ~llvmir_filename in
  if Sys.file_exists opt_llvmir_filename
  then dump_llvmir ~llvmir_filename:opt_llvmir_filename ~message:"After opt" t

let assemble_file ~asm_filename ~obj_filename =
  run_command
    [ Filename.quote (llvm_tool "llvm-mc");
      "-filetype=obj";
      "-triple=" ^ target_triple;
      "-o";
      Filename.quote obj_filename;
      Filename.quote asm_filename ]

let begin_assembly ~sourcefile =
  let t = get_current_compilation_unit "begin_asm" in
  t.sourcefile <- sourcefile

(* The symbols of the module that LLVM's frametable printer defines, each given
   by the module flag "oxcaml_<name>" *)
let printer_symbols =
  ["code_begin"; "code_end"; "data_begin"; "data_end"; "frametable"]

(* [write_module_metadata] numbers the module flags from 0, then the frame
   information. *)
let num_module_flags = List.length printer_symbols + 1

(* CR yusumez: Lift this to [Llvm_ir] when we have proper metadata support *)
let write_module_metadata ppf t =
  F.pp_line ppf "";
  (* Encoded like the other symbols (see [Llvm_ir.Ident.pp_t]), e.g. for module
     names with quotes *)
  List.iteri
    (fun i name ->
      F.pp_line ppf {|!%d = !{ i32 1, !"oxcaml_%s", !"%s" }|} i name
        (LL.Ident.to_string_encoded
           (LL.Ident.global (Cmm_helpers.make_symbol name))))
    printer_symbols;
  (* Tell LLVM's frametable printer to emit the short frame-descriptor format
     expected by this runtime: an escape byte before each descriptor, and no
     alignment padding. (The printer only emits escaped descriptors, whose wire
     format is shared with the classic layout.) *)
  F.pp_line ppf {|!%d = !{ i32 1, !"oxcaml_short_frametables", i32 1 }|}
    (List.length printer_symbols);
  F.pp_line ppf "!llvm.module.flags = !{ %s }"
    (String.concat ", "
       (List.map (Printf.sprintf "!%d") (List.init num_module_flags Fun.id)));
  (* In the order numbered by [statepoint_id_attr] *)
  let frame_info = List.rev t.frame_info_rev in
  let first_md = num_module_flags in
  if not (List.is_empty frame_info)
  then (
    F.pp_line ppf "!oxcaml.frame_info = !{%s}"
      (String.concat ", "
         (List.mapi (fun i _ -> Printf.sprintf "!%d" (first_md + i)) frame_info));
    List.iteri
      (fun i lengths ->
        let operands =
          Printf.sprintf "i64 %d" (List.length lengths)
          :: List.map (Printf.sprintf "i64 %d") lengths
        in
        F.pp_line ppf "!%d = !{%s}" (first_md + i) (String.concat ", " operands))
      frame_info)

let write_llvmir_to_file ppf t =
  (match t.sourcefile with
  | Some sourcefile ->
    F.pp_line ppf "source_filename = %a" F.pp_string_literal sourcefile
  | None -> ());
  F.pp_line ppf "target datalayout = \"%s\"" data_layout;
  F.pp_line ppf "target triple = \"%s\"\n" target_triple;
  List.iter (LL.Function.pp_t ppf) (List.rev t.function_defs);
  List.iter (LL.Data.pp_t ppf) (List.rev t.data_defs);
  (* Prevent globals from being reaped by global dead-code elimination. *)
  let globals = List.filter_map LL.Data.global_name (List.rev t.data_defs) in
  if not (List.is_empty globals)
  then
    F.pp_line ppf
      {|@llvm.compiler.used = appending global [%d x ptr] [%s], section "llvm.metadata"|}
      (List.length globals)
      (String.concat ", "
         (List.map
            (fun global ->
              F.asprintf "ptr %a" LL.Ident.pp_t (LL.Ident.global global))
            globals));
  F.pp_line ppf "";
  String.Map.iter
    (fun _ fundecl -> LL.Fundecl.pp_t ppf fundecl)
    t.called_intrinsics;
  if t.uses_personality
  then LL.Fundecl.pp_t ppf (LL.Fundecl.create personality [] None);
  F.pp_line ppf "";
  write_module_metadata ppf t

let end_assembly () =
  let t = get_current_compilation_unit "end_asm" in
  declare_data t;
  let llvmir_filename = llvmir_filename t in
  Misc.try_finally
    ~always:(fun () ->
      if not !Oxcaml_flags.keep_llvmir
      then (
        Misc.remove_file llvmir_filename;
        Misc.remove_file (opt_llvmir_filename ~llvmir_filename)))
    (fun () ->
      Out_channel.with_open_text llvmir_filename (fun oc ->
          let ppf = Format.formatter_of_out_channel oc in
          write_llvmir_to_file ppf t;
          Format.pp_print_flush ppf ());
      (* Optimise with opt and compile with llc *)
      let ret_code = compile_llvmir t ~llvmir_filename in
      (* Dump if -dllvmir passed *)
      if !Oxcaml_flags.dump_llvmir
      then (
        dump_llvmir_after_llvmize t ~llvmir_filename;
        dump_llvmir_after_opt t ~llvmir_filename);
      if ret_code <> 0
      then
        raise
          (Error
             (Llvm_tool_failed
                ( Option.value ~default:"(no source file specified)" t.sourcefile,
                  ret_code ))));
  current_compilation_unit := None

(* CR-someday gyorsh: currently, llvm backend can be selected at the compilation
   unit granularity only. It could be controlled at the function granularity. *)
(* CR-someday gyorsh: Avoiding the textual representation entirely by linking
   in the llvm library statically would improve compilation speed. *)
(* CR-someday gyorsh: assume 64-bit architecture *)
(* CR-someday yusumez: support other archs than x86-64 Linux for [target_triple]. *)
(* CR-someday yusumez: Functions are always external, regardless of [sym_global]. *)

(* Error report *)

let report_error ppf = function
  | Llvm_tool_failed (fn, ret_code) ->
    Format_doc.fprintf ppf "Error running opt/llc on %s: %d" fn ret_code
  | Unsupported_target ->
    Format_doc.fprintf ppf
      "The LLVM backend only supports amd64 Linux, but this compiler targets \
       %s %s"
      Config.architecture Config.system

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer_file report_error err)
    | _ -> None)
