(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Selection of pseudo-instructions, assignment of pseudo-registers,
   sequentialization. *)

open! Int_replace_polymorphic_compare

[@@@ocaml.warning "+a-4-40-41-42"]

open Cmm
module DLL = Doubly_linked_list
module Int = Numbers.Int
module V = Backend_var
module VP = Backend_var.With_provenance

module Or_never_returns = struct
  type 'a t =
    | Ok of 'a
    | Never_returns

  module Syntax = struct
    let ( let* ) x f =
      match x with Never_returns -> Never_returns | Ok x -> f x

    let ( let** ) x f = match x with Never_returns -> () | Ok x -> f x
  end
end

type trap_stack_info =
  | Unreachable
  | Reachable of Operation.trap_stack

type static_handler =
  { regs : Reg.t array list;
    traps_ref : trap_stack_info ref;
    label : Label.t
  }

type environment =
  { vars :
      (Reg.t array * Backend_var.Provenance.t option * Asttypes.mutable_flag)
      V.Map.t;
    static_exceptions : static_handler Static_label.Map.t;
        (** Which registers must be populated when jumping to the given handler.
        *)
    trap_stack : Operation.trap_stack;
    tailrec_label : Label.t;
    phantom_lets : V.Set.t;
    all_phantom_lets :
      (V.Provenance.t option * Cfg.phantom_defining_expr) V.Map.t ref
  }

let env_add ?(mut = Asttypes.Immutable) var regs env =
  let provenance = VP.provenance var in
  let var = VP.var var in
  { env with vars = V.Map.add var (regs, provenance, mut) env.vars }

let env_add_static_exception id v env label =
  let r = ref Unreachable in
  let s : static_handler = { regs = v; traps_ref = r; label } in
  ( { env with
      static_exceptions = Static_label.Map.add id s env.static_exceptions
    },
    r )

let env_find id env =
  let regs, _provenance, _mut = V.Map.find id env.vars in
  regs

let env_find_mut id env =
  let regs, provenance, mut = V.Map.find id env.vars in
  (match mut with
  | Asttypes.Mutable -> ()
  | Asttypes.Immutable ->
    Misc.fatal_errorf "Selectgen.env_find_mut: %a is not mutable" V.print id);
  regs, provenance

let env_find_regs_for_exception_extra_args id env =
  match Static_label.Map.find id env.static_exceptions with
  | { regs = _exn :: extra_args; _ } -> extra_args
  | { regs = []; _ } ->
    Misc.fatal_errorf "Exception handler for continuation %a has no parameters"
      Static_label.format id
  | exception Not_found ->
    Misc.fatal_errorf
      "Could not find exception extra args registers for continuation %a"
      Static_label.format id

let env_find_static_exception id env =
  try Static_label.Map.find id env.static_exceptions
  with Not_found ->
    Misc.fatal_errorf "Not found static exception id=%a" Static_label.format id

let env_set_trap_stack env trap_stack = { env with trap_stack }

let dbg_of_test (test : Cmm.expression) dbg =
  if not (Debuginfo.is_none dbg)
  then dbg
  else
    match test with
    | Cop (_, _, dbg) -> dbg
    | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
    | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
    | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Clet _ | Cphantom_let _
    | Cname_for_debugger _ | Ctuple _ | Csequence _ | Cifthenelse _ | Cswitch _
    | Ccatch _ | Cexit _ | Cinvalid _ ->
      Debuginfo.none

let phantom_vars_from_env env =
  if !Clflags.restrict_to_upstream_dwarf then None else Some env.phantom_lets

let rec combine_traps trap_stack = function
  | [] -> trap_stack
  | Push t :: l -> combine_traps (Operation.Specific_trap (t, trap_stack)) l
  | Pop _ :: l -> (
    match (trap_stack : Operation.trap_stack) with
    | Uncaught -> Misc.fatal_error "Trying to pop a trap from an empty stack"
    | Specific_trap (_, ts) -> combine_traps ts l)

let print_traps ppf traps =
  let rec print_traps ppf = function
    | Operation.Uncaught -> Format.fprintf ppf "T"
    | Operation.Specific_trap (lbl, ts) ->
      Format.fprintf ppf "%a::%a" Static_label.format lbl print_traps ts
  in
  Format.fprintf ppf "(%a)" print_traps traps

let set_traps nfail traps_ref base_traps exit_traps =
  let traps = combine_traps base_traps exit_traps in
  match !traps_ref with
  | Unreachable ->
    (* Format.eprintf "Traps for %a set to %a@." Static_label.format nfail
       print_traps traps; *)
    traps_ref := Reachable traps
  | Reachable prev_traps ->
    if not (Operation.equal_trap_stack prev_traps traps)
    then
      Misc.fatal_errorf
        "Mismatching trap stacks for continuation %a@.Previous traps: %a@.New \
         traps: %a"
        Static_label.format nfail print_traps prev_traps print_traps traps
    else ()

let set_traps_for_raise env =
  let ts = env.trap_stack in
  match ts with
  | Uncaught -> ()
  | Specific_trap (lbl, _) -> (
    match env_find_static_exception lbl env with
    | s -> set_traps lbl s.traps_ref ts [Pop lbl]
    | exception Not_found ->
      Misc.fatal_errorf "Trap %a not registered in env" Static_label.format lbl)

let trap_stack_is_empty env =
  match env.trap_stack with Uncaught -> true | Specific_trap _ -> false

let pop_all_traps env =
  let rec pop_all acc = function
    | Operation.Uncaught -> acc
    | Operation.Specific_trap (lbl, t) -> pop_all (Pop lbl :: acc) t
  in
  pop_all [] env.trap_stack |> List.rev

let env_create ~tailrec_label =
  { vars = V.Map.empty;
    static_exceptions = Static_label.Map.empty;
    trap_stack = Uncaught;
    tailrec_label;
    phantom_lets = V.Set.empty;
    all_phantom_lets = ref V.Map.empty
  }

let env_add_phantom_let var defining_expr env =
  if !Clflags.restrict_to_upstream_dwarf
  then env
  else
    (* Information about phantom lets is split at this stage:

       1. The phantom variables in scope are recorded in the environment and
       subsequently passed through CFG to Linear instructions via the
       phantom_available_before field.

       2. The defining expressions are accumulated (see [all_phantom_lets]) and
       eventually stored in the CFG's fun_phantom_lets field. *)
    (* A [None] defining expression means the variable has been optimised out;
       it is still recorded (as [Cphantom_optimised_out]) so that it remains
       consistent with [phantom_available_before] and other phantom lets may
       refer to it. *)
    let cfg_defining_expr : Cfg.phantom_defining_expr =
      match (defining_expr : Cmm.phantom_defining_expr option) with
      | None -> Cfg.phantom_optimised_out
      | Some defining_expr -> Cfg.phantom_defining_expr_of_cmm defining_expr
    in
    let provenance = VP.provenance var in
    let var = VP.var var in
    if V.Map.mem var !(env.all_phantom_lets)
    then Misc.fatal_errorf "Duplicate phantom let for variable %a" V.print var;
    env.all_phantom_lets
      := V.Map.add var (provenance, cfg_defining_expr) !(env.all_phantom_lets);
    { env with phantom_lets = V.Set.add var env.phantom_lets }

let phantom_lets_for_fundecl env = !(env.all_phantom_lets)

let select_mutable_flag : Asttypes.mutable_flag -> Operation.mutable_flag =
  function
  | Immutable -> Immutable
  | Mutable -> Mutable

(* Infer the type of the result of an operation *)

let oper_result_type = function
  | Capply { result_type = ty; _ } -> ty
  | Cextcall { ty; ty_args = _; alloc = _; func = _; _ } -> ty
  | Cload { memory_chunk; _ } -> typ_of_memory_chunk memory_chunk
  | Calloc _ -> typ_val
  | Cstore (_c, _) -> typ_void
  | Cdls_get -> typ_val
  | Ctls_get -> typ_val
  | Cdomain_index -> typ_naked_int
  | Cthread_self_id -> typ_tagged_int
  | Cprefetch _ -> typ_void
  | Catomic { op = Exchange | Compare_exchange; size = Word_val cls } ->
    (* The result is the previous contents of the atomic location. *)
    typ_of_scannable_class cls
  | Catomic
      { op = Fetch_and_add | Exchange | Compare_exchange;
        size = Thirtytwo | Sixtyfour
      }
  | Catomic { op = Compare_set; size = _ } ->
    typ_naked_int
  | Catomic { op = Add | Sub | Land | Lor | Lxor; size = Thirtytwo | Sixtyfour }
    ->
    typ_void
  | Catomic
      { op = Fetch_and_add | Add | Sub | Land | Lor | Lxor; size = Word_val _ }
    ->
    Misc.fatal_error "Select_utils.oper_result_type: arithmetic on a value"
  | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Cand | Cor | Cxor
  | Cnot | Clsl | Clsr | Casr | Cclz | Cctz | Cpopcnt | Cbswap _ | Ccmpi _
  | Ccmpf _ | Cextend_int _ ->
    typ_naked_int
  | Caddi128 | Csubi128 | Cmuli64 _ -> typ_int128
  | Caddv -> typ_val
  | Cadda ->
    (* The type also depends on the base: see [pointer_sum_type]. *)
    typ_addr
  | Cnegf Float64
  | Cabsf Float64
  | Caddf Float64
  | Csubf Float64
  | Cmulf Float64
  | Cdivf Float64 ->
    typ_float
  | Cnegf Float32
  | Cabsf Float32
  | Caddf Float32
  | Csubf Float32
  | Cmulf Float32
  | Cdivf Float32 ->
    typ_float32
  | Cpackf32 -> typ_float
  | Ccsel ty -> ty
  | Creinterpret_cast Value_of_int64 -> typ_val
  | Creinterpret_cast (V128_of_vec _) -> typ_vec128
  | Creinterpret_cast (V256_of_vec _) -> typ_vec256
  | Creinterpret_cast (V512_of_vec _) -> typ_vec512
  | Creinterpret_cast (Float_of_int64 | Float_of_float32) -> typ_float
  | Creinterpret_cast (Float32_of_int32 | Float32_of_float) -> typ_float32
  | Creinterpret_cast
      (Int64_of_value | Int64_of_pointer | Int64_of_float | Int32_of_float32) ->
    typ_naked_int
  | Creinterpret_cast Mask_of_int64 -> typ_mask
  | Creinterpret_cast Int64_of_mask -> typ_naked_int
  | Cstatic_cast (Float_of_float32 | Float_of_int64 Float64) -> typ_float
  | Cstatic_cast (Float32_of_float | Float_of_int64 Float32) -> typ_float32
  | Cstatic_cast (Int64_of_float (Float64 | Float32)) -> typ_naked_int
  | Cword_cast ty -> [| ty |]
  | Cstatic_cast (V128_of_scalar _) -> typ_vec128
  | Cstatic_cast (Scalar_of_v128 Float64x2) -> typ_float
  | Cstatic_cast (Scalar_of_v128 Float32x4) -> typ_float32
  | Cstatic_cast (Scalar_of_v128 Float16x8) ->
    Misc.fatal_error "float16x8: scalar type not supported"
  | Cstatic_cast (Scalar_of_v128 (Int8x16 | Int16x8 | Int32x4 | Int64x2)) ->
    typ_naked_int
  | Cstatic_cast (V256_of_scalar _) -> typ_vec256
  | Cstatic_cast (Scalar_of_v256 Float64x4) -> typ_float
  | Cstatic_cast (Scalar_of_v256 Float32x8) -> typ_float32
  | Cstatic_cast (Scalar_of_v256 Float16x16) ->
    Misc.fatal_error "float16x16: scalar type not supported"
  | Cstatic_cast (Scalar_of_v256 (Int8x32 | Int16x16 | Int32x8 | Int64x4)) ->
    typ_naked_int
  | Cstatic_cast (V512_of_scalar _) -> typ_vec512
  | Cstatic_cast (Scalar_of_v512 Float64x8) -> typ_float
  | Cstatic_cast (Scalar_of_v512 Float32x16) -> typ_float32
  | Cstatic_cast (Scalar_of_v512 Float16x32) ->
    Misc.fatal_error "float16x32: scalar type not supported"
  | Cstatic_cast (Scalar_of_v512 (Int8x64 | Int16x32 | Int32x16 | Int64x8)) ->
    typ_naked_int
  | Craise _ -> typ_void
  | Cprobe _ -> typ_void
  | Cprobe_is_enabled _ -> typ_naked_int
  | Copaque ty -> ty
  | Cpoll | Cpause -> typ_void
  | Cbeginregion ->
    (* This must not be typ_val; the begin-region operation returns a naked
       pointer into the local allocation stack. *)
    typ_naked_int
  | Cendregion -> typ_void
  | Ctuple_field (field, fields_ty) -> fields_ty.(field)

(* Infer the size in bytes of the result of an expression whose evaluation may
   be deferred (cf. [emit_parts]). *)

(* [size_reg_type] is placed here and not in [Reg_type] because it uses
   [Arch]. *)
let size_reg_type : Reg_type.t -> int = function
  | Gc_root | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer ->
    Arch.size_addr
  | Bits64 ->
    assert (Int.equal Arch.size_int Arch.size_addr);
    Arch.size_int
  | Float -> Arch.size_float
  | Float32 ->
    (* CR layouts v5.1: reconsider when float32 fields are efficiently packed.
       Note that packed float32_u arrays are handled via a separate path. *)
    Arch.size_float
  | Vec128 -> Arch.size_vec128
  | Gc_rootx2 ->
    assert (Int.equal (Arch.size_addr * 2) Arch.size_vec128);
    Arch.size_vec128
  | Vec256 ->
    assert (Int.equal (Arch.size_addr * 4) Arch.size_vec256);
    Arch.size_vec256
  | Vec512 ->
    assert (Int.equal (Arch.size_addr * 8) Arch.size_vec512);
    Arch.size_vec512
  | Mask ->
    assert (Int.equal Arch.size_int 8);
    Arch.size_int

let size_component c = size_reg_type (Reg_type.of_cmm_component c)

let size_typ mty =
  let size = ref 0 in
  for i = 0 to Array.length mty - 1 do
    size := !size + size_component mty.(i)
  done;
  !size

let size_expr_with ~size_of_var exp =
  let rec size localenv = function
    | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ -> Arch.size_int
    | Cconst_symbol (s, _) -> size_typ s.sym_type
    | Cconst_float _ -> Arch.size_float
    | Cconst_float32 _ ->
      (* CR layouts v5.1: reconsider when float32 fields are efficiently packed.
         Note that packed float32_u arrays are handled via a separate path. *)
      Arch.size_float
    | Cconst_vec128 _ -> Arch.size_vec128
    | Cconst_vec256 _ -> Arch.size_vec256
    | Cconst_vec512 _ -> Arch.size_vec512
    | Cconst_mask _ -> Arch.size_int
    | Cvar id -> (
      try V.Map.find id localenv with Not_found -> size_of_var id)
    | Ctuple el -> List.fold_right (fun e sz -> size localenv e + sz) el 0
    | Cop (op, _, _) -> size_typ (oper_result_type op)
    | Clet (id, arg, body) ->
      size (V.Map.add (VP.var id) (size localenv arg) localenv) body
    | Cphantom_let (_id, _defining_expr, body) -> size localenv body
    | Cname_for_debugger (_var, body) -> size localenv body
    | Csequence (_e1, e2) -> size localenv e2
    | _ -> Misc.fatal_error "Selection.size_expr"
  in
  size V.Map.empty exp

let size_expr env exp =
  size_expr_with exp ~size_of_var:(fun id ->
      try
        let regs = env_find id env in
        Array.fold_left (fun size r -> size + size_reg_type r.Reg.typ) 0 regs
      with Not_found ->
        Misc.fatal_error ("Selection.size_expr: unbound var " ^ V.unique_name id))

(* The types of the registers that hold words, as far as they can be told
   without selecting instructions. An answer of [Some ty] is exact: instruction
   selection puts the word in one register of type [ty]. *)

let reg_type_of_typ (ty : Cmm.typ) : Reg_type.t option =
  match ty with
  | [| component |] -> Some (Reg_type.of_cmm_component component)
  | _ -> None

(* The type of [Cadda (base, offset)]. A sum whose base the GC can ignore is an
   [Out_of_heap_data_pointer]. Any other sum is an [Addr]. *)
let pointer_sum_component (base : Reg_type.t) : Cmm.type_component =
  match base with
  | Bits64 | Out_of_heap_val | Out_of_heap_data_pointer ->
    Out_of_heap_data_pointer
  | Gc_root | Derived_heap_pointer | Code_pointer | Float | Vec128 | Vec256
  | Vec512 | Mask | Float32 | Gc_rootx2 ->
    Addr

(* [base] is the type of the register of the first argument, if it is known. *)
let reg_type_of_word_op (op : Cmm.operation) ~(base : Reg_type.t option) :
    Reg_type.t option =
  match op with
  | Cadda ->
    Option.map
      (fun base -> Reg_type.of_cmm_component (pointer_sum_component base))
      base
  | Ctuple_field _ ->
    (* The result is in the registers of the tuple, whatever their types. *)
    None
  | Capply _ | Cextcall _ | Cload _ | Calloc _ | Cstore _ | Caddi | Csubi
  | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Caddi128 | Csubi128 | Cmuli64 _
  | Cand | Cor | Cxor | Cnot | Clsl | Clsr | Casr | Cbswap _ | Ccsel _ | Cclz
  | Cctz | Cpopcnt | Cprefetch _ | Catomic _ | Ccmpi _ | Caddv | Cnegf _
  | Cabsf _ | Caddf _ | Csubf _ | Cmulf _ | Cdivf _ | Cpackf32
  | Creinterpret_cast _ | Cword_cast _ | Cstatic_cast _ | Ccmpf _ | Craise _
  | Cprobe _ | Cprobe_is_enabled _ | Copaque _ | Cbeginregion | Cendregion
  | Cdls_get | Ctls_get | Cdomain_index | Cthread_self_id | Cpoll | Cpause
  | Cextend_int _ ->
    reg_type_of_typ (oper_result_type op)

let rec reg_type_of_word_expr ~reg_type_of_var (expr : Cmm.expression) :
    Reg_type.t option =
  match expr with
  | Cvar var -> reg_type_of_var var
  | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ -> Some Bits64
  | Cconst_symbol (sym, _) -> reg_type_of_typ sym.sym_type
  | Cop (op, args, _) ->
    let base =
      match op, args with
      | Cadda, base :: _ -> reg_type_of_word_expr ~reg_type_of_var base
      | _, _ -> None
    in
    reg_type_of_word_op op ~base
  | Clet (var, defining_expr, body) ->
    let defining_expr_type =
      reg_type_of_word_expr ~reg_type_of_var defining_expr
    in
    let reg_type_of_var var' =
      if V.same var' (VP.var var)
      then defining_expr_type
      else reg_type_of_var var'
    in
    reg_type_of_word_expr ~reg_type_of_var body
  | Cphantom_let (_, _, body)
  | Cname_for_debugger (_, body)
  | Csequence (_, body) ->
    reg_type_of_word_expr ~reg_type_of_var body
  | Cconst_float32 _ | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _
  | Cconst_vec512 _ | Cconst_mask _ | Ctuple _ | Cifthenelse _ | Cswitch _
  | Ccatch _ | Cexit _ | Cinvalid _ ->
    None

(* A sum whose base has an unknown type is an [Addr]: an [Addr] is never wrongly
   kept across a safepoint, since it cannot be live across one at all. *)
let pointer_sum_type ~reg_type_of_var ~base : Cmm.typ =
  match reg_type_of_word_expr ~reg_type_of_var base with
  | Some base -> [| pointer_sum_component base |]
  | None -> typ_addr

(* Whether an operation only reads the registers of its arguments, and gives its
   result a register whose type does not depend on theirs. A call is such an
   operation: it moves its arguments into the locations of the calling
   convention, which do not depend on the types of words. So is an allocation,
   which stores its arguments into the new block, a raise, which moves them into
   the registers of the handler, and [Copaque], which moves its argument into
   its result. [Cadda] is not: the type of a sum depends on that of its base. *)
let only_reads_args (op : Cmm.operation) =
  match op with
  | Capply _ | Cextcall _ | Cload _ | Calloc _ | Cstore _ | Cprefetch _
  | Catomic _ | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Caddi128
  | Csubi128 | Cmuli64 _ | Cand | Cor | Cxor | Cnot | Clsl | Clsr | Casr
  | Cbswap _ | Ccsel _ | Cclz | Cctz | Cpopcnt | Ccmpi _ | Caddv
  | Creinterpret_cast _ | Cextend_int _ | Cstatic_cast _ | Craise _ | Copaque _
    ->
    true
  | Cadda | Cnegf _ | Cabsf _ | Caddf _ | Csubf _ | Cmulf _ | Cdivf _ | Cpackf32
  | Cword_cast _ | Ccmpf _ | Cprobe _ | Cprobe_is_enabled _ | Cbeginregion
  | Cendregion | Ctuple_field _ | Cdls_get | Ctls_get | Cdomain_index
  | Cthread_self_id | Cpoll | Cpause ->
    false

(* Whether an operation that only reads its argument can read a word from a
   register of type [source] in place of the result of a cast to [target].

   A cast to a type that the GC scans is kept: the word must be in a register
   that the GC scans from the cast onwards. So is a cast of a derived pointer to
   an integer, since the register of a derived pointer cannot be live across a
   safepoint, and a cast to an integer of a word whose register is not known,
   which may be a derived pointer. *)
let can_read_in_place_of_cast ~(source : Reg_type.t option)
    ~(target : Reg_type.t) =
  match target with
  | Bits64 -> (
    match source with
    | Some
        ( Gc_root | Bits64 | Out_of_heap_val | Out_of_heap_data_pointer
        | Code_pointer ) ->
      true
    | Some
        ( Derived_heap_pointer | Float | Vec128 | Vec256 | Vec512 | Mask
        | Float32 | Gc_rootx2 )
    | None ->
      false)
  | Out_of_heap_val | Out_of_heap_data_pointer | Code_pointer ->
    (* Only an integer can be cast to these types, and no integer is a derived
       pointer: see above. *)
    true
  | Gc_root | Derived_heap_pointer | Float | Vec128 | Vec256 | Vec512 | Mask
  | Float32 | Gc_rootx2 ->
    false

(* Whether instruction selection can give the result of an operation the type of
   a cast that is applied to it, instead of moving the result into a register of
   that type. The operation has one result, which is a word, and instruction
   selection puts it in a new register. *)
let cast_can_type_result_of (op : Cmm.operation) =
  match op with
  | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Cand | Cor | Cxor
  | Cnot | Clsl | Clsr | Casr | Cbswap _ | Cclz | Cctz | Cpopcnt | Ccmpi _
  | Cload _ | Capply _ ->
    true
  | Cextcall _ | Calloc _ | Cstore _ | Caddi128 | Csubi128 | Cmuli64 _ | Ccsel _
  | Cprefetch _ | Catomic _ | Caddv | Cadda | Cnegf _ | Cabsf _ | Caddf _
  | Csubf _ | Cmulf _ | Cdivf _ | Cpackf32 | Creinterpret_cast _ | Cword_cast _
  | Cstatic_cast _ | Ccmpf _ | Craise _ | Cprobe _ | Cprobe_is_enabled _
  | Copaque _ | Cbeginregion | Cendregion | Ctuple_field _ | Cdls_get | Ctls_get
  | Cdomain_index | Cthread_self_id | Cpoll | Cpause | Cextend_int _ ->
    false

(* Whether no safepoint can be reached while an expression is evaluated. *)
let rec reaches_no_safepoint (expr : Cmm.expression) =
  match expr with
  | Cvar _ | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _
  | Cconst_symbol _ ->
    true
  | Cop (op, args, _) -> (
    match op with
    | Caddi | Csubi | Cmuli | Cand | Cor | Cxor | Cnot | Clsl | Clsr | Casr
    | Caddv | Cadda | Cextend_int _ | Cword_cast _ ->
      List.for_all reaches_no_safepoint args
    | Capply _ | Cextcall _ | Cload _ | Calloc _ | Cstore _ | Cmulhi _ | Cdivi _
    | Cmodi _ | Caddi128 | Csubi128 | Cmuli64 _ | Cbswap _ | Ccsel _ | Cclz
    | Cctz | Cpopcnt | Cprefetch _ | Catomic _ | Ccmpi _ | Cnegf _ | Cabsf _
    | Caddf _ | Csubf _ | Cmulf _ | Cdivf _ | Cpackf32 | Creinterpret_cast _
    | Cstatic_cast _ | Ccmpf _ | Craise _ | Cprobe _ | Cprobe_is_enabled _
    | Copaque _ | Cbeginregion | Cendregion | Ctuple_field _ | Cdls_get
    | Ctls_get | Cdomain_index | Cthread_self_id | Cpoll | Cpause ->
      false)
  | Cconst_float32 _ | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _
  | Cconst_vec512 _ | Cconst_mask _ | Clet _ | Cphantom_let _
  | Cname_for_debugger _ | Ctuple _ | Csequence _ | Cifthenelse _ | Cswitch _
  | Ccatch _ | Cexit _ | Cinvalid _ ->
    false

(* [Cconst_tagged_int] and [Cword_cast] record the types of words for
   [Cmm_invariants.check_machtypes]. A tagged constant is selected as an integer
   constant.

   The result of [Cword_cast ty] is in a register of type
   [Reg_type.of_cmm_component ty]. A cast is removed in three cases, in none of
   which removing it changes the type of a register that is bound or joined.

   The first is that its argument is known to be in a register of that type
   already.

   The second is that it is a cast to a type that the GC ignores, and an
   argument of an operation that only reads it. The operation reads the argument
   of the cast instead, so no register holds the result of the cast. A cast that
   is kept is such an operation.

   The third is that it is a cast to a type that the GC scans, in the address of
   a load or of a store, and no safepoint can be reached between the cast and
   the access: the access reads the word before the GC can run. This is the case
   of a field of the result of [%int_as_pointer].

   This lets the patterns of instruction selection match the arithmetic of
   tagged integers, and the addresses of loads and stores, as if there were no
   casts. Every other cast is kept. Instruction selection gives the type that
   the cast asks for to the result of its argument, if that is an operation (see
   [cast_can_type_result_of]), and otherwise moves its argument into a register
   of that type.

   The arguments of an exit are read in the same way as those of an operation:
   they are moved into the registers of the parameters of the handler, whose
   types are those of the parameters. So is the result that the function
   returns, which is moved into the location of the result.

   The type of a variable is that of its defining expression, of its function
   parameter or of its handler parameter. The type of a join is the least upper
   bound of the types of its arms that return, as instruction selection computes
   it; it is only used to let an operation read a join in place of a cast of
   it, which is right whatever the register of the join turns out to be, unless
   it is a derived pointer. Where a type is not known, a cast is kept, and takes
   no move if the registers agree. *)
(* What is known of the register that holds the result of an expression. *)
type result_register =
  | Register of Reg_type.t
      (** Instruction selection puts the result in one register of this type. *)
  | Joined_register of Reg_type.t
      (** The result is a join. Its register should be of this type, the least
          upper bound of the types of the registers of the arms that return: see
          [join] and [join_array] below, and [Ssa_of_cmm.join]. Nothing that
          would be wrong for a register of another type relies on this: it only
          lets an operation read the register in place of a cast. *)
  | Unknown_register
  | Never_returns

(* [Cextend_int] of a load becomes the load that extends in that way, whose
   chunk this gives. Any other [Cextend_int] becomes the shifts, or the mask,
   that instruction selection recognizes as an extension. *)
let extending_chunk (from : Cmm.int_width) (signedness : Scalar.Signedness.t) :
    Cmm.memory_chunk =
  match from, signedness with
  | Int8, Signed -> Byte_signed
  | Int8, Unsigned -> Byte_unsigned
  | Int16, Signed -> Sixteen_signed
  | Int16, Unsigned -> Sixteen_unsigned
  | Int32, Signed -> Thirtytwo_signed
  | Int32, Unsigned -> Thirtytwo_unsigned
  | Int64, (Signed | Unsigned) -> Word_int

let erase_word_types (f : Cmm.fundecl) ~invalid_returns : Cmm.expression =
  let bind env var (result : result_register) =
    match result with
    | Register _ | Joined_register _ -> V.Map.add (VP.var var) result env
    | Unknown_register | Never_returns -> V.Map.remove (VP.var var) env
  in
  let register_of_typ ty : result_register =
    match reg_type_of_typ ty with
    | Some ty -> Register ty
    | None -> Unknown_register
  in
  let bind_params env params =
    List.fold_left
      (fun env (var, ty) -> bind env var (register_of_typ ty))
      env params
  in
  (* The type of the register, if it is certain. *)
  let certain (result : result_register) : Reg_type.t option =
    match result with
    | Register ty -> Some ty
    | Joined_register _ | Unknown_register | Never_returns -> None
  in
  let likely (result : result_register) : Reg_type.t option =
    match result with
    | Register ty | Joined_register ty -> Some ty
    | Unknown_register | Never_returns -> None
  in
  (* [base] is the result of the first argument. *)
  let result_of_op (op : Cmm.operation) ~(base : result_register) :
      result_register =
    match op with
    | Craise _ | Capply { returns = false; _ } | Cextcall { returns = false; _ }
      ->
      Never_returns
    | Cadda -> (
      match base with
      | Register base ->
        Register (Reg_type.of_cmm_component (pointer_sum_component base))
      | Joined_register base ->
        Joined_register (Reg_type.of_cmm_component (pointer_sum_component base))
      | Unknown_register | Never_returns -> Unknown_register)
    | Capply { returns = true; _ }
    | Cextcall { returns = true; _ }
    | Cload _ | Calloc _ | Cstore _ | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _
    | Cmodi _ | Caddi128 | Csubi128 | Cmuli64 _ | Cand | Cor | Cxor | Cnot
    | Clsl | Clsr | Casr | Cbswap _ | Ccsel _ | Cclz | Cctz | Cpopcnt
    | Cprefetch _ | Catomic _ | Ccmpi _ | Caddv | Cnegf _ | Cabsf _ | Caddf _
    | Csubf _ | Cmulf _ | Cdivf _ | Cpackf32 | Creinterpret_cast _
    | Cword_cast _ | Cstatic_cast _ | Ccmpf _ | Cprobe _ | Cprobe_is_enabled _
    | Copaque _ | Cbeginregion | Cendregion | Ctuple_field _ | Cdls_get
    | Ctls_get | Cdomain_index | Cthread_self_id | Cpoll | Cpause
    | Cextend_int _ -> (
      match reg_type_of_word_op op ~base:None with
      | Some ty -> Register ty
      | None -> Unknown_register)
  in
  let join (result1 : result_register) (result2 : result_register) :
      result_register =
    match result1, result2 with
    | Never_returns, result | result, Never_returns -> result
    | Unknown_register, (Unknown_register | Register _ | Joined_register _)
    | (Register _ | Joined_register _), Unknown_register ->
      Unknown_register
    | (Register ty1 | Joined_register ty1), (Register ty2 | Joined_register ty2)
      -> (
      match ty1, ty2 with
      | ( ( Gc_root | Derived_heap_pointer | Bits64 | Out_of_heap_val
          | Out_of_heap_data_pointer ),
          ( Gc_root | Derived_heap_pointer | Bits64 | Out_of_heap_val
          | Out_of_heap_data_pointer ) ) ->
        Joined_register (Reg_type.lub_component ty1 ty2)
      | ( ( Code_pointer | Float | Vec128 | Vec256 | Vec512 | Mask | Float32
          | Gc_rootx2 ),
          _ )
      | ( _,
          ( Code_pointer | Float | Vec128 | Vec256 | Vec512 | Mask | Float32
          | Gc_rootx2 ) ) ->
        if Reg_type.equal ty1 ty2 then Joined_register ty1 else Unknown_register
      )
  in
  (* An expression does not return if a part of it that is always evaluated does
     not. *)
  let unless_never_returns (parts : result_register list)
      (result : result_register) : result_register =
    if
      List.exists
        (fun (part : result_register) ->
          match part with
          | Never_returns -> true
          | Register _ | Joined_register _ | Unknown_register -> false)
        parts
    then Never_returns
    else result
  in
  (* [tail] is whether the function returns the result of the expression. *)
  let rec erase env ~tail (expr : Cmm.expression) :
      Cmm.expression * result_register =
    match expr with
    | Cconst_tagged_int (n, dbg) ->
      let n = Cmm.encode_tagged_int n in
      let expr : Cmm.expression =
        if Nativeint.equal (Nativeint.of_int (Nativeint.to_int n)) n
        then Cconst_int (Nativeint.to_int n, dbg)
        else Cconst_natint (n, dbg)
      in
      expr, Register Bits64
    | Cconst_int _ | Cconst_natint _ -> expr, Register Bits64
    | Cconst_symbol (sym, _) -> expr, register_of_typ sym.sym_type
    | Cvar var -> (
      ( expr,
        match V.Map.find_opt var env with
        | Some result -> result
        | None -> Unknown_register ))
    | Cop (Cword_cast _, [_], _) when tail ->
      (* The return reads the result: it moves it into the location of the
         result of the function. *)
      erase_read_operand env expr
    | Cop (Cword_cast ty, [arg], dbg) -> (
      let arg, arg_result = erase_read_operand env arg in
      let target = Reg_type.of_cmm_component ty in
      match arg_result with
      | Register arg_type when Reg_type.equal arg_type target ->
        arg, Register target
      | Register _ | Joined_register _ | Unknown_register ->
        (* Instruction selection takes no move for this cast if its argument
           turns out to be in a register of the type of the cast. *)
        Cop (Cword_cast ty, [arg], dbg), Register target
      | Never_returns -> Cop (Cword_cast ty, [arg], dbg), Never_returns)
    | Cop (Cextend_int { from; signedness }, [arg], dbg) ->
      let unused_bits = (8 * Arch.size_int) - Cmm.bits_of_int_width from in
      let arg, arg_result = erase_read_operand env arg in
      let extended : Cmm.expression =
        match arg, signedness with
        | Cop (Cload ({ memory_chunk; _ } as load), address, dbg), _
          when Cmm.equal_typ
                 (Cmm.typ_of_memory_chunk memory_chunk)
                 [| Naked_int from |] ->
          let memory_chunk = extending_chunk from signedness in
          Cop (Cload { load with memory_chunk }, address, dbg)
        | arg, Signed ->
          let unused_bits : Cmm.expression = Cconst_int (unused_bits, dbg) in
          Cop (Casr, [Cop (Clsl, [arg; unused_bits], dbg); unused_bits], dbg)
        | arg, Unsigned ->
          let mask = Nativeint.shift_right_logical (-1n) unused_bits in
          Cop (Cand, [arg; Cconst_natint (mask, dbg)], dbg)
      in
      extended, unless_never_returns [arg_result] (Register Bits64)
    | Cop ((Cload _ as op), [address], dbg) ->
      let address, address_result = erase_address env address in
      ( Cop (op, [address], dbg),
        unless_never_returns [address_result]
          (result_of_op op ~base:Unknown_register) )
    | Cop ((Cstore _ as op), [address; value], dbg) ->
      let address, address_result =
        if reaches_no_safepoint value
        then erase_address env address
        else erase_read_operand env address
      in
      let value, value_result = erase_read_operand env value in
      ( Cop (op, [address; value], dbg),
        unless_never_returns
          [address_result; value_result]
          (result_of_op op ~base:Unknown_register) )
    | Cop (Cadda, base :: offsets, dbg) ->
      (* Reading the base in place of a cast must not change the type of the
         sum. *)
      let same_sum ~source ~target =
        match certain source with
        | Some source ->
          Cmm.equal_type_component
            (pointer_sum_component source)
            (pointer_sum_component target)
        | None -> false
      in
      let base, base_result = erase_operand env base ~and_if:same_sum in
      let offsets, offset_results =
        List.split (List.map (erase_read_operand env) offsets)
      in
      ( Cop (Cadda, base :: offsets, dbg),
        unless_never_returns
          (base_result :: offset_results)
          (result_of_op Cadda ~base:base_result) )
    | Cop (op, args, dbg) when only_reads_args op ->
      let args, arg_results =
        List.split (List.map (erase_read_operand env) args)
      in
      ( Cop (op, args, dbg),
        unless_never_returns arg_results
          (result_of_op op ~base:Unknown_register) )
    | Cop (op, args, dbg) ->
      let args, arg_results =
        List.split (List.map (erase env ~tail:false) args)
      in
      ( Cop (op, args, dbg),
        unless_never_returns arg_results
          (result_of_op op ~base:Unknown_register) )
    | Clet (var, defining_expr, body) ->
      let defining_expr, defining_expr_result =
        erase env ~tail:false defining_expr
      in
      let body, result = erase (bind env var defining_expr_result) ~tail body in
      ( Clet (var, defining_expr, body),
        unless_never_returns [defining_expr_result] result )
    | Cphantom_let (var, defining_expr, body) ->
      let body, result = erase env ~tail body in
      Cphantom_let (var, defining_expr, body), result
    | Cname_for_debugger (var, body) ->
      let body, result = erase env ~tail body in
      Cname_for_debugger (var, body), result
    | Csequence (expr1, expr2) ->
      let expr1, result1 = erase env ~tail:false expr1 in
      let expr2, result2 = erase env ~tail expr2 in
      Csequence (expr1, expr2), unless_never_returns [result1] result2
    | Ctuple exprs ->
      let exprs, results =
        List.split (List.map (erase env ~tail:false) exprs)
      in
      Ctuple exprs, unless_never_returns results Unknown_register
    | Cifthenelse
        (cond, ifso_dbg, ifso_annots, ifso, ifnot_dbg, ifnot_annots, ifnot, dbg)
      ->
      let cond, cond_result = erase_read_operand env cond in
      let ifso, ifso_result = erase env ~tail ifso in
      let ifnot, ifnot_result = erase env ~tail ifnot in
      ( Cifthenelse
          ( cond,
            ifso_dbg,
            ifso_annots,
            ifso,
            ifnot_dbg,
            ifnot_annots,
            ifnot,
            dbg ),
        unless_never_returns [cond_result] (join ifso_result ifnot_result) )
    | Cswitch (scrutinee, index, cases, dbg) ->
      let result = ref Never_returns in
      let cases =
        Array.map
          (fun (case, dbg, annots) ->
            let case, case_result = erase env ~tail case in
            result := join !result case_result;
            case, dbg, annots)
          cases
      in
      let scrutinee, scrutinee_result = erase_read_operand env scrutinee in
      ( Cswitch (scrutinee, index, cases, dbg),
        unless_never_returns [scrutinee_result] !result )
    | Ccatch (flag, handlers, body) ->
      let body, body_result = erase env ~tail body in
      let result = ref body_result in
      let erase_handler
          ({ label; params; body; dbg; is_cold } : Cmm.static_handler) :
          Cmm.static_handler =
        let body, handler_result = erase (bind_params env params) ~tail body in
        result := join !result handler_result;
        { label; params; body; dbg; is_cold }
      in
      let handlers = List.map erase_handler handlers in
      Ccatch (flag, handlers, body), !result
    | Cexit (label, args, traps) ->
      ( Cexit (label, List.map (erase_untyped_read_operand env) args, traps),
        Never_returns )
    | Cinvalid _ ->
      (* Where the zero-alloc check is enabled, an invalid expression is
         selected as an operation that returns a naked integer. *)
      expr, if invalid_returns then Register Bits64 else Never_returns
    | Cconst_float32 _ | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _
    | Cconst_vec512 _ | Cconst_mask _ ->
      expr, Unknown_register
  (* An argument of an operation that only reads it. *)
  and erase_operand env (expr : Cmm.expression) ~and_if :
      Cmm.expression * result_register =
    match expr with
    | Cop (Cword_cast ty, [arg], dbg) -> (
      let arg, arg_result = erase_read_operand env arg in
      let target = Reg_type.of_cmm_component ty in
      match arg_result with
      | Register source when Reg_type.equal source target ->
        arg, Register target
      | Never_returns -> Cop (Cword_cast ty, [arg], dbg), Never_returns
      | Register _ | Joined_register _ | Unknown_register ->
        if
          can_read_in_place_of_cast ~source:(likely arg_result) ~target
          && and_if ~source:arg_result ~target
        then arg, arg_result
        else Cop (Cword_cast ty, [arg], dbg), Register target)
    | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
    | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
    | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Clet _ | Cphantom_let _
    | Cname_for_debugger _ | Ctuple _ | Cop _ | Csequence _ | Cifthenelse _
    | Cswitch _ | Ccatch _ | Cexit _ | Cinvalid _ ->
      erase env ~tail:false expr
  and erase_read_operand env expr =
    erase_operand env expr ~and_if:(fun ~source:_ ~target:_ -> true)
  and erase_untyped_read_operand env expr = fst (erase_read_operand env expr)
  (* The address of a load or of a store that evaluates nothing else which can
     reach a safepoint. The type of the register of the address does not matter,
     since the access reads it at once. *)
  and erase_address env (expr : Cmm.expression) :
      Cmm.expression * result_register =
    match expr with
    | Cop (Cword_cast ty, [arg], _) -> (
      match Reg_type.of_cmm_component ty with
      | Gc_root ->
        (* Only an integer can be cast to a value. *)
        erase_read_operand env arg
      | Derived_heap_pointer | Bits64 | Out_of_heap_val | Code_pointer
      | Out_of_heap_data_pointer | Float | Vec128 | Vec256 | Vec512 | Mask
      | Float32 | Gc_rootx2 ->
        erase_read_operand env expr)
    | Cop (Cadda, base :: offsets, dbg)
      when List.for_all reaches_no_safepoint offsets ->
      let base, base_result = erase_address env base in
      let offsets, offset_results =
        List.split (List.map (erase_read_operand env) offsets)
      in
      ( Cop (Cadda, base :: offsets, dbg),
        (* The register of this sum is read at once, so its type is not
           needed. *)
        unless_never_returns (base_result :: offset_results) Unknown_register )
    | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
    | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
    | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Clet _ | Cphantom_let _
    | Cname_for_debugger _ | Ctuple _ | Cop _ | Csequence _ | Cifthenelse _
    | Cswitch _ | Ccatch _ | Cexit _ | Cinvalid _ ->
      erase_read_operand env expr
  in
  fst (erase (bind_params V.Map.empty f.fun_args) ~tail:true f.fun_body)

let create_regs ty =
  Array.map (fun c -> Reg.create (Reg_type.of_cmm_component c)) ty

let create_regs_with_id ~id ty =
  Array.map (fun c -> Reg.create_with_id ~id (Reg_type.of_cmm_component c)) ty

(* Name of function being compiled *)
let current_function_name = ref ""

let current_function_is_check_enabled = ref false

module Effect = struct
  type t =
    | None
    | Raise
    | Arbitrary

  let join t1 t2 =
    match t1, t2 with
    | None, t2 -> t2
    | t1, None -> t1
    | Raise, Raise -> Raise
    | Arbitrary, _ | _, Arbitrary -> Arbitrary

  let pure = function None -> true | Raise | Arbitrary -> false
end

module Coeffect = struct
  type t =
    | None
    | Read_mutable
    | Arbitrary

  let join t1 t2 =
    match t1, t2 with
    | None, t2 -> t2
    | t1, None -> t1
    | Read_mutable, Read_mutable -> Read_mutable
    | Arbitrary, _ | _, Arbitrary -> Arbitrary

  let copure = function None -> true | Read_mutable | Arbitrary -> false
end

module Effect_and_coeffect : sig
  type t

  val none : t

  val arbitrary : t

  val effect_ : t -> Effect.t

  val coeffect : t -> Coeffect.t

  val pure_and_copure : t -> bool

  val effect_only : Effect.t -> t

  val coeffect_only : Coeffect.t -> t

  val create : Effect.t -> Coeffect.t -> t

  val join : t -> t -> t

  val join_list_map : 'a list -> ('a -> t) -> t
end = struct
  type t = Effect.t * Coeffect.t

  let none = Effect.None, Coeffect.None

  let arbitrary = Effect.Arbitrary, Coeffect.Arbitrary

  let effect_ (e, _ce) = e

  let coeffect (_e, ce) = ce

  let pure_and_copure (e, ce) = Effect.pure e && Coeffect.copure ce

  let effect_only e = e, Coeffect.None

  let coeffect_only ce = Effect.None, ce

  let create e ce = e, ce

  let join (e1, ce1) (e2, ce2) = Effect.join e1 e2, Coeffect.join ce1 ce2

  let join_list_map xs f =
    match xs with
    | [] -> none
    | x :: xs -> List.fold_left (fun acc x -> join acc (f x)) (f x) xs
end

let select_effects (e : Cmm.effects) : Effect.t =
  match e with No_effects -> None | Arbitrary_effects -> Arbitrary

let select_coeffects (e : Cmm.coeffects) : Coeffect.t =
  match e with No_coeffects -> None | Has_coeffects -> Arbitrary

(* [emit_parts] and [emit_parts_list] force right-to-left evaluation order as
   required by the Flambda [Un_anf] pass (and to be consistent with the bytecode
   compiler). *)

let may_defer_evaluation ec ~effects_after =
  let module EC = Effect_and_coeffect in
  match EC.effect_ ec with
  | Arbitrary | Raise ->
    (* Preserve the ordering of effectful expressions by evaluating them early
       (in the correct order) and assigning their results to temporaries. We can
       avoid this in just one case: if we know that every [exp'] in the original
       expression list (cf. [emit_parts_list]) to be evaluated after [exp]
       cannot possibly affect the result of [exp] or depend on the result of
       [exp], then [exp] may be deferred. (Checking purity here is not enough:
       we need to check copurity too to avoid e.g. moving mutable reads earlier
       than the raising of an exception.) *)
    EC.pure_and_copure effects_after
  | None -> (
    match EC.coeffect ec with
    | None ->
      (* Pure expressions may be moved. *)
      true
    | Read_mutable -> (
      (* Read-mutable expressions may only be deferred if evaluation of every
         [exp'] (for [exp'] as in the comment above) has no effects "worse" (in
         the sense of the ordering in [t]) than raising an exception. *)
      match EC.effect_ effects_after with
      | None | Raise -> true
      | Arbitrary -> false)
    | Arbitrary -> (
      (* Arbitrary expressions may only be deferred if evaluation of every
         [exp'] (for [exp'] as in the comment above) has no effects. *)
      match EC.effect_ effects_after with
      | None -> true
      | Arbitrary | Raise -> false))

let emit_parts ~effects_of ~is_simple_expr ~emit ~bind_result env ~effects_after
    exp : _ Or_never_returns.t =
  let open Or_never_returns.Syntax in
  (* Even though some expressions may look like they can be deferred from the
     (co)effect analysis, it may be forbidden to move them. *)
  if may_defer_evaluation (effects_of exp) ~effects_after && is_simple_expr exp
  then Ok (exp, env)
  else
    let* r = emit env exp in
    if Array.length r = 0
    then Or_never_returns.Ok (Cmm.Ctuple [], env)
    else
      (* The normal case: introduce a fresh temp to hold the result. *)
      let id = V.create_local "bind" in
      Ok (Cmm.Cvar id, bind_result env id r)

let emit_parts_list ~effects_of ~is_simple_expr ~emit ~bind_result env exp_list
    : _ Or_never_returns.t =
  let module EC = Effect_and_coeffect in
  let open Or_never_returns.Syntax in
  let exp_list_right_to_left, _effect =
    (* Annotate each expression with the (co)effects that happen after it when
       the original expression list is evaluated from right to left. The
       resulting expression list has the rightmost expression first. *)
    List.fold_left
      (fun (exp_list, effects_after) exp ->
        (exp, effects_after) :: exp_list, EC.join (effects_of exp) effects_after)
      ([], EC.none) exp_list
  in
  List.fold_left
    (fun acc (exp, effects_after) ->
      let* result, env = acc in
      let* exp_result, env =
        emit_parts ~effects_of ~is_simple_expr ~emit ~bind_result env
          ~effects_after exp
      in
      Or_never_returns.Ok (exp_result :: result, env))
    (Or_never_returns.Ok ([], env))
    exp_list_right_to_left

let chunk_of_reg_type : Reg_type.t -> Cmm.memory_chunk = function
  | Float -> Double
  | Float32 -> Single { reg = Float32 }
  (* SIMD memory operations are unaligned by default. Aligned bigarray
     operations are handled separately via cmm. *)
  | Vec128 -> Onetwentyeight_unaligned
  | Vec256 -> Twofiftysix_unaligned
  | Vec512 -> Fivetwelve_unaligned
  | Mask -> Word_mask
  | Gc_root | Derived_heap_pointer -> Word_val
  | Bits64 -> Word_int
  | Out_of_heap_val -> Word_static_block
  | Code_pointer -> Word_code_pointer
  | Out_of_heap_data_pointer -> Word_out_of_heap_data_pointer
  | Gc_rootx2 ->
    Misc.fatal_error "Select_utils.chunk_of_reg_type: unexpected Gc_rootx2"

let chunk_of_type_component c = chunk_of_reg_type (Reg_type.of_cmm_component c)

let float_test_of_float_comparison :
    Cmm.float_width ->
    Cmm.float_comparison ->
    label_false:Label.t ->
    label_true:Label.t ->
    Cfg.float_test =
 fun width comparison ~label_false ~label_true ->
  let lt, eq, gt, uo =
    match comparison with
    | CFeq -> label_false, label_true, label_false, label_false
    | CFneq -> label_true, label_false, label_true, label_true
    | CFlt -> label_true, label_false, label_false, label_false
    | CFnlt -> label_false, label_true, label_true, label_true
    | CFgt -> label_false, label_false, label_true, label_false
    | CFngt -> label_true, label_true, label_false, label_true
    | CFle -> label_true, label_true, label_false, label_false
    | CFnle -> label_false, label_false, label_true, label_true
    | CFge -> label_false, label_true, label_true, label_false
    | CFnge -> label_true, label_false, label_false, label_true
  in
  { width; lt; eq; gt; uo }

let int_test_of_integer_comparison :
    Cmm.integer_comparison ->
    immediate:int option ->
    label_false:Label.t ->
    label_true:Label.t ->
    Cfg.int_test =
 fun comparison ~immediate:imm ~label_false ~label_true ->
  let lt, eq, gt, is_signed =
    let module S = Scalar.Signedness in
    match comparison with
    | Ceq -> label_false, label_true, label_false, S.Signed
    | Cne -> label_true, label_false, label_true, S.Signed
    | Clt -> label_true, label_false, label_false, S.Signed
    | Cgt -> label_false, label_false, label_true, S.Signed
    | Cle -> label_true, label_true, label_false, S.Signed
    | Cge -> label_false, label_true, label_true, S.Signed
    | Cult -> label_true, label_false, label_false, S.Unsigned
    | Cugt -> label_false, label_false, label_true, S.Unsigned
    | Cule -> label_true, label_true, label_false, S.Unsigned
    | Cuge -> label_false, label_true, label_true, S.Unsigned
  in
  { lt; eq; gt; is_signed; imm }

let terminator_of_test :
    Operation.test ->
    label_false:Label.t ->
    label_true:Label.t ->
    Cfg.terminator =
 fun test ~label_false ~label_true ->
  let int_test comparison immediate =
    int_test_of_integer_comparison comparison ~immediate ~label_false
      ~label_true
  in
  match test with
  | Itruetest -> Truth_test { ifso = label_true; ifnot = label_false }
  | Ifalsetest -> Truth_test { ifso = label_false; ifnot = label_true }
  | Iinttest comparison -> Int_test (int_test comparison None)
  | Iinttest_imm (comparison, value) ->
    Int_test (int_test comparison (Some value))
  | Ifloattest (w, comparison) ->
    Float_test
      (float_test_of_float_comparison w comparison ~label_false ~label_true)
  | Ioddtest -> Parity_test { ifso = label_false; ifnot = label_true }
  | Ieventest -> Parity_test { ifso = label_true; ifnot = label_false }

module Stack_offset_and_exn = struct
  (* This module derives exception edges from block-level [can_raise]. It runs
     before CFG simplification; [Cfg.remove_blocks] adjusts stack offsets when
     dead handlers are removed. *)
  type handler_stack = Label.t list

  let fun_name = ref ""

  let compute_stack_offset ~stack_offset ~traps =
    stack_offset + (Proc.trap_size_in_bytes () * List.length traps)

  let check_and_set_stack_offset :
      'a Cfg.instruction -> stack_offset:int -> traps:handler_stack -> unit =
   fun instr ~stack_offset ~traps ->
    assert (instr.stack_offset = Cfg.invalid_stack_offset);
    Cfg.set_stack_offset instr (compute_stack_offset ~stack_offset ~traps)

  let process_terminator :
      stack_offset:int ->
      traps:handler_stack ->
      Cfg.terminator Cfg.instruction ->
      int * handler_stack =
   fun ~stack_offset ~traps term ->
    check_and_set_stack_offset term ~stack_offset ~traps;
    match term.desc with
    | Tailcall_self _
      when stack_offset <> 0 || List.compare_length_with traps 0 <> 0 ->
      Misc.fatal_errorf
        "Cfgize.Stack_offset_and_exn.process_terminator: unexpected handler on \
         self tailcall (id=%a)"
        InstructionId.format term.id
    | Never | Always _ | Parity_test _ | Truth_test _ | Float_test _
    | Int_test _ | Switch _ | Return | Raise _ | Tailcall_self _
    | Tailcall_func _ | Call_no_return _ | External_call_no_return _ | Invalid _
    | Call _ | Prim _ ->
      stack_offset, traps

  let rec process_basic :
      Cfg.t ->
      stack_offset:int ->
      traps:handler_stack ->
      Cfg.basic Cfg.instruction ->
      int * handler_stack =
   fun cfg ~stack_offset ~traps instr ->
    check_and_set_stack_offset instr ~stack_offset ~traps;
    match instr.desc with
    | Pushtrap { lbl_handler } ->
      update_block cfg lbl_handler ~stack_offset ~traps;
      stack_offset, lbl_handler :: traps
    | Poptrap { lbl_handler } -> (
      match traps with
      | [] ->
        Misc.fatal_errorf
          "Cfgize.Stack_offset_and_exn.process_basic: trying to pop from an \
           empty stack (id=%a)"
          InstructionId.format instr.id
      | top_trap :: traps ->
        (* CR-soon gyorsh: investigate why this check sometimes fails. *)
        if not (Label.equal lbl_handler top_trap)
        then
          Misc.fatal_errorf
            "Cfgize.Stack_offset_and_exn.process_basic: poptrap label %a does \
             not match top of trap stack %a (stack_offset = %d) in CFG of %s\n"
            Label.print lbl_handler Label.print top_trap stack_offset !fun_name;
        stack_offset, traps)
    | Op (Stackoffset n) -> stack_offset + n, traps
    | Op
        ( Move | Spill | Reload | Const_int _ | Const_float _ | Const_float32 _
        | Const_symbol _ | Const_vec128 _ | Const_vec256 _ | Const_vec512 _
        | Const_mask _ | Load _ | Store _ | Intop _ | Int128op _ | Intop_imm _
        | Intop_atomic _ | Floatop _ | Csel _ | Static_cast _
        | Reinterpret_cast _ | Probe_is_enabled _ | Opaque | Begin_region
        | End_region | Specific _ | Name_for_debugger _ | Dls_get | Tls_get
        | Domain_index | Thread_self_id | Poll | Pause | Trace_pc_guard_gate
        | Trace_pc_guard _ | Alloc _ )
    | Reloadretaddr | Prologue | Epilogue ->
      stack_offset, traps
    | Stack_check _ ->
      Misc.fatal_error
        "Cfgize.Stack_offset_and_exn.process_basic: unexpected stack check"

  (* The argument [stack_offset] has a different meaning from the field
     [stack_offset] of Cfg's basic_blocks and instructions. The argument
     [stack_offset] refers to the offset derived from Istackoffset operations
     only, whereas the field also includes the trap stack depth in bytes. Both
     are non-negative. See [compute_stack_offset]. *)
  and update_block :
      Cfg.t -> Label.t -> stack_offset:int -> traps:handler_stack -> unit =
   fun cfg label ~stack_offset ~traps ->
    let block = Cfg.get_block_exn cfg label in
    let was_invalid =
      if block.stack_offset = Cfg.invalid_stack_offset
      then true
      else (
        assert (block.stack_offset = compute_stack_offset ~stack_offset ~traps);
        false)
    in
    if was_invalid
    then (
      block.stack_offset <- compute_stack_offset ~stack_offset ~traps;
      let stack_offset, traps =
        DLL.fold_left block.body ~init:(stack_offset, traps)
          ~f:(fun (stack_offset, traps) instr ->
            process_basic cfg ~stack_offset ~traps instr)
      in
      let stack_offset, traps =
        process_terminator ~stack_offset ~traps block.terminator
      in
      (* non-exceptional successors *)
      Label.Set.iter
        (update_block cfg ~stack_offset ~traps)
        (Cfg.successor_labels ~normal:true ~exn:false block);
      (* exceptional successor *)
      if block.can_raise
      then (
        assert (Option.is_none block.exn);
        match traps with
        | [] -> ()
        | handler_label :: _ -> block.exn <- Some handler_label))

  let update_cfg : Cfg.t -> unit =
   fun cfg ->
    fun_name := cfg.fun_name;
    update_block cfg cfg.entry_label ~stack_offset:0 ~traps:[]
end

let make_stack_offset stack_ofs = Cfg.Op (Stackoffset stack_ofs)

let make_name_for_debugger ~ident ~which_parameter ~provenance ~regs =
  Cfg.Op
    (Operation.Name_for_debugger { ident; which_parameter; provenance; regs })

let make_const_int x = Operation.Const_int x

let make_const_float32 x = Operation.Const_float32 x

let make_const_float x = Operation.Const_float x

let make_const_vec128 x = Operation.Const_vec128 x

let make_const_vec256 x = Operation.Const_vec256 x

let make_const_vec512 x = Operation.Const_vec512 x

let make_const_symbol x = Operation.Const_symbol x

let insert_debug (env : environment) sub_cfg basic dbg arg res =
  let phantom_available_before = phantom_vars_from_env env in
  Sub_cfg.add_instruction sub_cfg basic arg res dbg ~phantom_available_before

let insert_op_debug_returning_id (env : environment) sub_cfg op dbg arg res =
  let phantom_available_before = phantom_vars_from_env env in
  let instr =
    Sub_cfg.make_instr (Cfg.Op op) arg res dbg ~phantom_available_before
  in
  Sub_cfg.add_instruction' sub_cfg instr;
  instr.id

let insert (env : environment) sub_cfg basic arg res =
  (* CR mshinwell: fix debuginfo *)
  let phantom_available_before = phantom_vars_from_env env in
  Sub_cfg.add_instruction sub_cfg basic arg res Debuginfo.none
    ~phantom_available_before

let insert' (env : environment) sub_cfg term arg res =
  (* CR mshinwell: fix debuginfo *)
  let phantom_available_before = phantom_vars_from_env env in
  Sub_cfg.set_terminator sub_cfg term arg res Debuginfo.none
    ~phantom_available_before

let insert_debug' (env : environment) sub_cfg basic dbg arg res =
  let phantom_available_before = phantom_vars_from_env env in
  Sub_cfg.set_terminator sub_cfg basic arg res dbg ~phantom_available_before

let insert_op_debug' (env : environment) sub_cfg op dbg rs rd =
  let phantom_available_before = phantom_vars_from_env env in
  Sub_cfg.set_terminator sub_cfg op rs rd dbg ~phantom_available_before;
  rd

let insert_move env sub_cfg src dst =
  (* This should never be called on regs with incompatible [typ]s, but the
     zero-alloc checker may unconditionally assume the result of
     caml_flambda2_invalid is typ_naked_int. *)
  if not (Reg.same src dst)
  then insert env sub_cfg (Op Move) [| src |] [| dst |]

let insert_moves env sub_cfg src dst =
  for i = 0 to min (Array.length src) (Array.length dst) - 1 do
    insert_move env sub_cfg src.(i) dst.(i)
  done

(* Insert moves and stack offsets for function arguments and results *)

let insert_move_args env sub_cfg arg loc stacksize =
  if stacksize <> 0
  then insert env sub_cfg (make_stack_offset stacksize) [||] [||];
  insert_moves env sub_cfg arg loc

let call_arg_locations (call : Cfg.func_call_operation) args =
  let rarg =
    match call with
    | Indirect _ -> Array.sub args 1 (Array.length args - 1)
    | Direct _ -> args
  in
  let loc_arg, stack_ofs = Proc.loc_arguments (Reg.typv rarg) in
  rarg, loc_arg, stack_ofs

let call_arg_for_terminator (call : Cfg.func_call_operation) args loc_arg =
  match call with
  | Indirect _ -> Array.append [| args.(0) |] loc_arg
  | Direct _ -> loc_arg

let result_needs_mask_of_int64 (src : Reg.t) (dst : Reg.t) =
  (* The C ABI passes masks in GPRs. *)
  Reg_type.equal dst.typ Mask && Reg_type.equal src.typ Bits64

let insert_move_result env sub_cfg (src : Reg.t) (dst : Reg.t) =
  if result_needs_mask_of_int64 src dst
  then
    insert env sub_cfg (Op (Reinterpret_cast Mask_of_int64)) [| src |] [| dst |]
  else insert_move env sub_cfg src dst

let insert_move_results env sub_cfg loc res stacksize =
  for i = 0 to min (Array.length loc) (Array.length res) - 1 do
    insert_move_result env sub_cfg loc.(i) res.(i)
  done;
  if stacksize <> 0
  then insert env sub_cfg (make_stack_offset (-stacksize)) [||] [||]

let maybe_emit_naming_op env sub_cfg ~bound_name regs =
  match bound_name with
  | None -> ()
  | Some bound_name -> (
    let provenance = Backend_var.With_provenance.provenance bound_name in
    match provenance with
    | None -> ()
    | Some provenance_inner ->
      let which_parameter =
        match Backend_var.Provenance.is_parameter provenance_inner with
        | Local -> None
        | Parameter { index } -> Some index
      in
      let bound_name = Backend_var.With_provenance.var bound_name in
      let naming_op =
        Operation.Name_for_debugger
          { ident = bound_name; provenance; which_parameter; regs }
      in
      insert_debug env sub_cfg (Cfg.Op naming_op) Debuginfo.none [||] [||])

let join env (opt_r1 : _ Or_never_returns.t) sub_cfg1
    (opt_r2 : _ Or_never_returns.t) sub_cfg2 ~bound_name : _ Or_never_returns.t
    =
  let maybe_emit_naming_op sub_cfg =
    maybe_emit_naming_op env sub_cfg ~bound_name
  in
  match opt_r1, opt_r2 with
  | Never_returns, _ -> opt_r2
  | _, Never_returns -> opt_r1
  | Ok r1, Ok r2 ->
    let l1 = Array.length r1 in
    assert (l1 = Array.length r2);
    let r = Array.make l1 Reg.dummy in
    for i = 0 to l1 - 1 do
      let typ = Reg_type.lub_component r1.(i).Reg.typ r2.(i).Reg.typ in
      r.(i) <- Reg.create typ;
      insert_move env sub_cfg1 r1.(i) r.(i);
      maybe_emit_naming_op sub_cfg1 [| r.(i) |];
      insert_move env sub_cfg2 r2.(i) r.(i);
      maybe_emit_naming_op sub_cfg2 [| r.(i) |]
    done;
    Ok r

let join_array env rs ~bound_name : _ Or_never_returns.t =
  let maybe_emit_naming_op sub_cfg =
    maybe_emit_naming_op env sub_cfg ~bound_name
  in
  let some_res = ref Or_never_returns.Never_returns in
  for i = 0 to Array.length rs - 1 do
    let r, _ = rs.(i) in
    match (r : _ Or_never_returns.t) with
    | Never_returns -> ()
    | Ok r -> (
      match !some_res with
      | Never_returns ->
        some_res := Or_never_returns.Ok (r, Array.map (fun r -> r.Reg.typ) r)
      | Ok (r', types) ->
        let types =
          Array.map2 (fun r typ -> Reg_type.lub_component r.Reg.typ typ) r types
        in
        some_res := Or_never_returns.Ok (r', types))
  done;
  match !some_res with
  | Never_returns -> Never_returns
  | Ok (template, types) ->
    let size_res = Array.length template in
    let res = Array.make size_res Reg.dummy in
    for i = 0 to size_res - 1 do
      res.(i) <- Reg.create types.(i)
    done;
    for i = 0 to Array.length rs - 1 do
      let r, sub_cfg = rs.(i) in
      match (r : _ Or_never_returns.t) with
      | Never_returns -> ()
      | Ok r ->
        insert_moves env sub_cfg r res;
        maybe_emit_naming_op sub_cfg res
    done;
    Ok res

let basic_op op : Cfg.basic_or_terminator = Basic (Op op)
