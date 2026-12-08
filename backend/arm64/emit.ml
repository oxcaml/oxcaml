(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Gallium, INRIA Rocquencourt           *)
(*                 Benedikt Meurer, University of Siegen                  *)
(*                        The OxCaml developers                           *)
(*                                                                        *)
(*   Copyright 2024--2026 Jane Street Group LLC                           *)
(*   Copyright 2013 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*   Copyright 2012 Benedikt Meurer.                                      *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-40-41-42"]

(* Emission of ARM assembly code, 64-bit mode *)

(* Correctness: carefully consider any use of [Config], [Clflags],
   [Oxcaml_flags] and shared variables. For details, see [asmgen.mli]. *)

open Arch
open Proc
open Reg
open! Operation
open Linear
open Emitaux
module Ast = Arm64_ast.Ast
module Cond = Ast.Cond
module Float_cond = Ast.Float_cond
module Simd_int_cmp = Ast.Simd_int_cmp
module Branch_cond = Ast.Branch_cond
module A = Ast.DSL.Acc
module D = Asm_targets.Asm_directives
module H = Dsl_helpers
module I = Ast.Instruction_name
module L = Asm_targets.Asm_label
module O = Ast.DSL
module R = Ast.Reg
module S = Asm_targets.Asm_symbol
open! Int_replace_polymorphic_compare

(* Emitter environment *)

type gc_call =
  { gc_lbl : L.t; (* Entry label *)
    gc_return_lbl : L.t; (* Where to branch after GC *)
    (* The frame descriptor is recorded (and its return-address label defined)
       when the out-of-line GC stub is emitted, rather than at the allocation
       site, so that frame descriptors are emitted in increasing return-address
       order. *)
    gc_frame_lbl : label; (* Linear label of the frame descriptor *)
    gc_frame_size : int;
    gc_live_offset : int list;
    gc_frame_dbg : frame_debuginfo
  }

type local_realloc_call =
  { lr_lbl : L.t;
    lr_return_lbl : L.t;
    lr_dbg : Debuginfo.t
  }

type stack_realloc =
  { sc_label : L.t; (* Label of the reallocation code. *)
    sc_return : L.t; (* Label to return to after reallocation. *)
    sc_max_frame_size_in_bytes : int; (* Size for reallocation. *)
    sc_frame : bool; (* Whether the frame is allocated at the stack check. *)
    sc_cfa_offset : int (* Offset of the CFA from sp at the stack check. *)
  }

module Env : sig
  (* Values of type [t] are mutable *)
  type t

  val create :
    fastcode_flag:bool ->
    num_stack_slots:int Stack_class.Tbl.t ->
    (* The [num_stack_slots] table will be copied by this function *)
    prologue_required:bool ->
    contains_calls:bool ->
    function_name:string ->
    tailrec_entry_point:L.t option ->
    frame_at_labels:bool Label.Tbl.t ->
    t

  val copy : t -> t

  val fastcode_flag : t -> bool

  val stack_offset : t -> int

  val set_stack_offset : t -> int -> unit

  val prologue_required : t -> bool

  val contains_calls : t -> bool

  val frame_at_label : t -> label -> bool option

  val cfi_frame : t -> bool

  val set_cfi_frame : t -> bool -> unit

  val call_gc_sites : t -> gc_call list

  val add_call_gc_site : t -> gc_call -> unit

  val local_realloc_sites : t -> local_realloc_call list

  val add_local_realloc_site : t -> local_realloc_call -> unit

  val stack_realloc : t -> stack_realloc option

  val set_stack_realloc : t -> stack_realloc -> unit

  val function_name : t -> string

  val tailrec_entry_point : t -> L.t option

  val frame_size : t -> int

  val slot_offset : t -> Reg.stack_location -> Stack_class.t -> int

  val stack_operand :
    t ->
    Reg.t ->
    [`Mem of Ast.Addressing_mode.single] Ast.Operand.t H.stack_result

  val find_or_add_float32_literal : t -> int32 -> L.t

  val find_or_add_float_literal : t -> int64 -> L.t

  val find_or_add_vec128_literal : t -> Cmm.vec128_bits -> L.t

  val float32_literals : t -> (int32 * L.t) list

  val float_literals : t -> (int64 * L.t) list

  val vec128_literals : t -> (Cmm.vec128_bits * L.t) list
end = struct
  type t =
    { fastcode_flag : bool;
      mutable stack_offset : int;
      (* CR mshinwell/xclerc: [num_stack_slots] is never modified, so we could
         avoid the copy. Maybe try to make it immutable *)
      num_stack_slots : int Stack_class.Tbl.t;
      prologue_required : bool;
      contains_calls : bool;
      (* Whether the frame is allocated when control reaches a label: see
         [compute_frame_at_labels]. *)
      frame_at_labels : bool Label.Tbl.t;
      (* Whether the CFI directives emitted so far describe code that runs with
         the frame allocated: [Lprologue] and [emit_cfi_for_frame] set it. It is
         not changed from [Lepilogue_open] to [Lepilogue_close], where there is
         only the return or the tail call, since [Lepilogue_close] restores the
         CFA. [emit_stack_realloc], whose code comes last, does not keep it up
         to date. *)
      mutable cfi_frame : bool;
      mutable call_gc_sites : gc_call list;
      mutable local_realloc_sites : local_realloc_call list;
      mutable stack_realloc : stack_realloc option;
      function_name : string;
      tailrec_entry_point : L.t option;
      float32_literals : (int32 * L.t) list ref;
      float_literals : (int64 * L.t) list ref;
      vec128_literals : (Cmm.vec128_bits * L.t) list ref
    }

  let create ~fastcode_flag ~num_stack_slots ~prologue_required ~contains_calls
      ~function_name ~tailrec_entry_point ~frame_at_labels =
    { fastcode_flag;
      stack_offset = 0;
      num_stack_slots = Stack_class.Tbl.copy num_stack_slots;
      prologue_required;
      contains_calls;
      frame_at_labels;
      cfi_frame = false;
      call_gc_sites = [];
      local_realloc_sites = [];
      stack_realloc = None;
      function_name;
      tailrec_entry_point;
      float32_literals = ref [];
      float_literals = ref [];
      vec128_literals = ref []
    }

  let copy t =
    { t with
      num_stack_slots = Stack_class.Tbl.copy t.num_stack_slots;
      float32_literals = ref !(t.float32_literals);
      float_literals = ref !(t.float_literals);
      vec128_literals = ref !(t.vec128_literals)
    }

  let fastcode_flag t = t.fastcode_flag

  let stack_offset t = t.stack_offset

  let set_stack_offset t v = t.stack_offset <- v

  let prologue_required t = t.prologue_required

  let contains_calls t = t.contains_calls

  (* [None] for the labels of a function that [compute_frame_at_labels] was not
     run on, for a label that its scan did not reach, and for a label that
     branch relaxation created afterwards. The last is where a conditional
     branch falls through, so the code after it runs in the state of the code
     before it. *)
  let frame_at_label t label = Label.Tbl.find_opt t.frame_at_labels label

  let cfi_frame t = t.cfi_frame

  let set_cfi_frame t v = t.cfi_frame <- v

  let call_gc_sites t = t.call_gc_sites

  let add_call_gc_site t site = t.call_gc_sites <- site :: t.call_gc_sites

  let local_realloc_sites t = t.local_realloc_sites

  let add_local_realloc_site t site =
    t.local_realloc_sites <- site :: t.local_realloc_sites

  let stack_realloc t = t.stack_realloc

  let set_stack_realloc t v = t.stack_realloc <- Some v

  let function_name t = t.function_name

  let tailrec_entry_point t = t.tailrec_entry_point

  let frame_size t =
    Proc.frame_size ~stack_offset:t.stack_offset
      ~contains_calls:t.contains_calls ~num_stack_slots:t.num_stack_slots

  let slot_offset t loc stack_class =
    let offset =
      Proc.slot_offset loc ~stack_class ~stack_offset:t.stack_offset
        ~fun_contains_calls:t.contains_calls
        ~fun_num_stack_slots:t.num_stack_slots
    in
    match offset with
    | Bytes_relative_to_stack_pointer n -> n
    | Bytes_relative_to_domainstate_pointer _ ->
      Misc.fatal_errorf "Not a stack slot"

  let stack_operand t r =
    H.stack ~stack_offset:t.stack_offset ~contains_calls:t.contains_calls
      ~num_stack_slots:t.num_stack_slots r

  let find_or_add_literal literals f =
    match List.assoc_opt f !literals with
    | Some lbl -> lbl
    | None ->
      (* CR sspies: The [Text] section here is incorrect. We should be in the
         respective section of the literal type (i.e., 16 or 8 bytes). The code
         below uses the [Text] section, because that is the section that we are
         in when we emit literals in the function body. Only macOS currently
         switches to a dedicated section. *)
      let lbl = L.create Text in
      literals := (f, lbl) :: !literals;
      lbl

  let find_or_add_float32_literal t f = find_or_add_literal t.float32_literals f

  let find_or_add_float_literal t f = find_or_add_literal t.float_literals f

  let find_or_add_vec128_literal t f = find_or_add_literal t.vec128_literals f

  let float32_literals t = !(t.float32_literals)

  let float_literals t = !(t.float_literals)

  let vec128_literals t = !(t.vec128_literals)
end

(* CR mshinwell: maybe the following two functions should move to a new
   Cmm.Symbol module, which would include Cmm.symbol as the type "t"? *)

(* Convert Cmm.is_global to Asm_symbol.visibility *)
let visibility_of_cmm_global : Cmm.is_global -> S.visibility = function
  | Cmm.Global -> S.Global
  | Cmm.Local -> S.Local

(* Create symbol from Cmm.symbol, preserving visibility *)
let symbol_of_cmm_symbol (s : Cmm.symbol) : S.t =
  S.create ~visibility:(visibility_of_cmm_global s.sym_global) s.sym_name

(* Scratch FP/SIMD register 7 in various widths. - S7: used for float32
   load/store conversions - D7, V8B_7, B7: used for popcnt emulation when CSSC
   is unavailable *)
let reg_s7 = O.reg_op (R.reg_s 7)

let reg_d7 = O.reg_op (R.reg_d 7)

let reg_v8b_7 = O.reg_op (R.reg_v8b 7)

let reg_b7 = O.reg_op (R.reg_b 7)

(* Names for special regs *)

let reg_domain_state_ptr = phys_reg Int X28

let reg_trap_ptr = phys_reg Int X26

let reg_x_trap_ptr = H.reg_x reg_trap_ptr

let reg_alloc_ptr = phys_reg Int X27

let reg_tmp1 = phys_reg Int X16

(* AST register for reg_tmp1, used as memory base *)
let reg_tmp1_base = R.reg_x 16

let reg_x_tmp1 = H.reg_x reg_tmp1

(* Second scratch, used only by [emit_stack_probes] *)
let reg_tmp2 = phys_reg Int X17

let reg_x_tmp2 = H.reg_x reg_tmp2

let reg_x_alloc_ptr = H.reg_x reg_alloc_ptr

let reg_x8 = phys_reg Int X8

let reg_x_x8 = H.reg_x reg_x8

let reg_stack_arg_begin = H.reg_x (phys_reg Int X20)

let reg_stack_arg_end = H.reg_x (phys_reg Int X21)

(* Callee-saved register used to store the OCaml stack pointer around a noalloc
   external call. *)
let reg_x_extcall_saved_sp = H.reg_x (phys_reg Int X19)

(** Turn a Linear label into an assembly label. The section is checked against
    the section tracked by [D] when emitting label definitions. *)
let label_to_asm_label (l : label) ~(section : Asm_targets.Asm_section.t) : L.t
    =
  L.create_int section (Label.to_int l)

(* Mark a symbol as global, with protected visibility on ELF if enabled.
   Protected visibility prevents symbol interposition, which allows direct
   addressing to be used safely. This matches amd64 behavior. *)
let global_maybe_protected sym =
  D.global sym;
  if (not macosx) && !Oxcaml_flags.symbol_visibility_protected
  then D.protected sym

(* Convenience functions for symbols and labels *)
let symbol ?offset reloc s = O.symbol (Ast.Symbol.create_symbol reloc ?offset s)

let label ?offset reloc lbl =
  O.symbol (Ast.Symbol.create_label reloc ?offset lbl)

let runtime_function sym = symbol (Needs_reloc CALL26) sym

let local_label lbl = label Same_section_and_unit lbl

module Validated_mem_offset = Ast.DSL.Validated_mem_offset

(* Create a symbol or label reference depending on whether the symbol is local.
   Local symbols are defined as labels (not linker symbols) to avoid ELF
   visibility issues, so references to them must also use labels. *)
let symbol_or_label_for_data ?offset reloc s =
  if S.is_local s
  then label ?offset reloc (L.create_label_for_local_symbol Data s)
  else symbol ?offset reloc s

(* labelled instruction helpers *)
let labelled_ins1 lbl instr op =
  D.define_label lbl;
  A.ins1 instr op

let labelled_ins4 lbl instr ops =
  D.define_label lbl;
  A.ins4 instr ops

(* Simd condition/rounding mode conversion *)
module Simd_cond = struct
  let create (c : Simd.Cond.t) : Simd_int_cmp.t =
    match c with
    | EQ -> Simd_int_cmp.EQ
    | GE -> Simd_int_cmp.GE
    | GT -> Simd_int_cmp.GT
    | LE -> Simd_int_cmp.LE
    | LT -> Simd_int_cmp.LT
end

module Simd_rounding_mode = struct
  let create (rm : Simd.Rounding_mode.t) : Ast.Rounding_mode.t =
    match rm with
    | Neg_inf -> M
    | Pos_inf -> P
    | Zero -> Z
    | Current -> X
    | Nearest -> N
end

(* SIMD instruction handling *)

(* CR mshinwell for TheNumbat: consider making simd_selection generate the AST
   types directly, as was done for amd64. *)
let simd_instr (op : Simd.operation) (i : Linear.instruction) =
  let module Lane_index = Ast.Neon_reg_name.Lane_index in
  (* Check register constraints for instructions that require res = arg0 *)
  (match[@ocaml.warning "-4"] op with
  | Copyq_laneq_s64 _ | Setq_lane_s8 _ | Setq_lane_s16 _ | Setq_lane_s32 _
  | Setq_lane_s64 _ | Movn_high_s64 | Qmovn_high_s64 | Qmovn_high_s32
  | Qmovn_high_u32 | Movn_high_s32 | Qmovn_high_s16 | Qmovn_high_u16
  | Movn_high_s16 ->
    if not (Reg.same_loc i.res.(0) i.arg.(0))
    then
      Misc.fatal_errorf
        "simd_instr: Instruction %s requires res and arg0 to be the same \
         register"
        (Simd.print_name op)
  | _ -> ());
  let module RM = Simd_rounding_mode in
  let open A.Tupled in
  (* CR mshinwell: let open A.Ins in *)
  let open H in
  let arg = i.arg in
  let res = i.res in
  match op with
  (* Vector floating-point arithmetic - V4S *)
  | Addq_f32 -> ins3 FADD_vector (v4s_v4s_v4s i)
  | Subq_f32 -> ins3 FSUB_vector (v4s_v4s_v4s i)
  | Mulq_f32 -> ins3 FMUL_vector (v4s_v4s_v4s i)
  | Divq_f32 -> ins3 FDIV_vector (v4s_v4s_v4s i)
  (* Vector floating-point arithmetic - V2D *)
  | Addq_f64 -> ins3 FADD_vector (v2d_v2d_v2d i)
  | Subq_f64 -> ins3 FSUB_vector (v2d_v2d_v2d i)
  | Mulq_f64 -> ins3 FMUL_vector (v2d_v2d_v2d i)
  | Divq_f64 -> ins3 FDIV_vector (v2d_v2d_v2d i)
  (* Vector integer arithmetic - ADD *)
  | Addq_s64 -> ins3 ADD_vector (v2d_v2d_v2d i)
  | Addq_s32 -> ins3 ADD_vector (v4s_v4s_v4s i)
  | Addq_s16 -> ins3 ADD_vector (v8h_v8h_v8h i)
  | Addq_s8 -> ins3 ADD_vector (v16b_v16b_v16b i)
  (* Vector integer arithmetic - SUB *)
  | Subq_s64 -> ins3 SUB_vector (v2d_v2d_v2d i)
  | Subq_s32 -> ins3 SUB_vector (v4s_v4s_v4s i)
  | Subq_s16 -> ins3 SUB_vector (v8h_v8h_v8h i)
  | Subq_s8 -> ins3 SUB_vector (v16b_v16b_v16b i)
  (* Vector integer arithmetic - MUL *)
  | Mulq_s32 -> ins3 MUL_vector (v4s_v4s_v4s i)
  | Mulq_s16 -> ins3 MUL_vector (v8h_v8h_v8h i)
  (* Vector integer arithmetic - NEG *)
  | Negq_s64 -> ins2 NEG_vector (v2d_v2d i)
  | Negq_s32 -> ins2 NEG_vector (v4s_v4s i)
  | Negq_s16 -> ins2 NEG_vector (v8h_v8h i)
  | Negq_s8 -> ins2 NEG_vector (v16b_v16b i)
  (* Vector min/max - floating-point *)
  | Minq_f32 -> ins3 FMIN_vector (v4s_v4s_v4s i)
  | Minq_f64 -> ins3 FMIN_vector (v2d_v2d_v2d i)
  | Maxq_f32 -> ins3 FMAX_vector (v4s_v4s_v4s i)
  | Maxq_f64 -> ins3 FMAX_vector (v2d_v2d_v2d i)
  (* Vector min/max - signed integer *)
  | Minq_s32 -> ins3 SMIN_vector (v4s_v4s_v4s i)
  | Minq_s16 -> ins3 SMIN_vector (v8h_v8h_v8h i)
  | Minq_s8 -> ins3 SMIN_vector (v16b_v16b_v16b i)
  | Maxq_s32 -> ins3 SMAX_vector (v4s_v4s_v4s i)
  | Maxq_s16 -> ins3 SMAX_vector (v8h_v8h_v8h i)
  | Maxq_s8 -> ins3 SMAX_vector (v16b_v16b_v16b i)
  (* Vector min/max - unsigned integer *)
  | Minq_u32 -> ins3 UMIN_vector (v4s_v4s_v4s i)
  | Minq_u16 -> ins3 UMIN_vector (v8h_v8h_v8h i)
  | Minq_u8 -> ins3 UMIN_vector (v16b_v16b_v16b i)
  | Maxq_u32 -> ins3 UMAX_vector (v4s_v4s_v4s i)
  | Maxq_u16 -> ins3 UMAX_vector (v8h_v8h_v8h i)
  | Maxq_u8 -> ins3 UMAX_vector (v16b_v16b_v16b i)
  (* Vector logical operations - all use V16B *)
  | Orrq_s32 | Orrq_s64 | Orrq_s16 | Orrq_s8 ->
    ins3 ORR_vector (v16b_v16b_v16b i)
  | Andq_s32 | Andq_s64 | Andq_s16 | Andq_s8 ->
    ins3 AND_vector (v16b_v16b_v16b i)
  | Eorq_s32 | Eorq_s64 | Eorq_s16 | Eorq_s8 ->
    ins3 EOR_vector (v16b_v16b_v16b i)
  | Mvnq_s32 | Mvnq_s64 | Mvnq_s16 | Mvnq_s8 -> ins2 MVN_vector (v16b_v16b i)
  (* Vector absolute value *)
  | Absq_s64 -> ins2 ABS_vector (v2d_v2d i)
  | Absq_s32 -> ins2 ABS_vector (v4s_v4s i)
  | Absq_s16 -> ins2 ABS_vector (v8h_v8h i)
  | Absq_s8 -> ins2 ABS_vector (v16b_v16b i)
  (* Vector sqrt and reciprocal estimates *)
  | Sqrtq_f32 -> ins2 FSQRT_vector (v4s_v4s i)
  | Sqrtq_f64 -> ins2 FSQRT_vector (v2d_v2d i)
  | Rsqrteq_f32 -> ins2 FRSQRTE_vector (v4s_v4s i)
  | Rsqrteq_f64 -> ins2 FRSQRTE_vector (v2d_v2d i)
  | Recpeq_f32 -> ins2 FRECPE_vector (v4s_v4s i)
  (* Vector conversions *)
  (* CR mshinwell for TheNumbat: convert manual indexing (e.g. res.(0),
     arg.(0)) to helper functions for consistency with other operations. *)
  | Cvtq_s32_f32 -> ins2 FCVTZS_vector (v4s_v4s i)
  | Cvtq_s64_f64 -> ins2 FCVTZS_vector (v2d_v2d i)
  | Cvtnq_s32_f32 -> ins2 FCVTNS_vector (v4s_v4s i)
  | Cvtnq_s64_f64 -> ins2 FCVTNS_vector (v2d_v2d i)
  | Cvtq_f32_s32 -> ins2 SCVTF_vector (v4s_v4s i)
  | Cvtq_f64_s64 -> ins2 SCVTF_vector (v2d_v2d i)
  | Cvt_f64_f32 -> ins2 FCVTL_vector (reg_v2d res.(0), reg_v2s arg.(0))
  | Cvt_f32_f64 -> ins2 FCVTN_vector (reg_v2s res.(0), reg_v2d arg.(0))
  (* Vector extend/narrow operations - signed extend *)
  | Movl_s32 -> ins2 (SXTL V2D_V2S) (reg_v2d res.(0), reg_v2s arg.(0))
  | Movl_s16 -> ins2 (SXTL V4S_V4H) (reg_v4s res.(0), reg_v4h arg.(0))
  | Movl_s8 -> ins2 (SXTL V8H_V8B) (reg_v8h res.(0), reg_v8b arg.(0))
  (* Vector extend/narrow operations - unsigned extend *)
  | Movl_u32 -> ins2 (UXTL V2D_V2S) (reg_v2d res.(0), reg_v2s arg.(0))
  | Movl_u16 -> ins2 (UXTL V4S_V4H) (reg_v4s res.(0), reg_v4h arg.(0))
  | Movl_u8 -> ins2 (UXTL V8H_V8B) (reg_v8h res.(0), reg_v8b arg.(0))
  (* Vector narrow operations *)
  | Movn_s64 -> ins2 (XTN V2S_V2D) (reg_v2s res.(0), reg_v2d arg.(0))
  | Movn_s32 -> ins2 (XTN V4H_V4S) (reg_v4h res.(0), reg_v4s arg.(0))
  | Movn_s16 -> ins2 (XTN V8B_V8H) (reg_v8b res.(0), reg_v8h arg.(0))
  (* Vector narrow high operations - uses arg.(1) for source *)
  | Movn_high_s64 -> ins2 (XTN2 V4S_V2D) (reg_v4s res.(0), reg_v2d arg.(1))
  | Movn_high_s32 -> ins2 (XTN2 V8H_V4S) (reg_v8h res.(0), reg_v4s arg.(1))
  | Movn_high_s16 -> ins2 (XTN2 V16B_V8H) (reg_v16b res.(0), reg_v8h arg.(1))
  (* Vector saturating narrow operations *)
  | Qmovn_s64 -> ins2 (SQXTN V2S_V2D) (reg_v2s res.(0), reg_v2d arg.(0))
  | Qmovn_s32 -> ins2 (SQXTN V4H_V4S) (reg_v4h res.(0), reg_v4s arg.(0))
  | Qmovn_s16 -> ins2 (SQXTN V8B_V8H) (reg_v8b res.(0), reg_v8h arg.(0))
  | Qmovn_high_s64 -> ins2 (SQXTN2 V4S_V2D) (reg_v4s res.(0), reg_v2d arg.(1))
  | Qmovn_high_s32 -> ins2 (SQXTN2 V8H_V4S) (reg_v8h res.(0), reg_v4s arg.(1))
  | Qmovn_high_s16 -> ins2 (SQXTN2 V16B_V8H) (reg_v16b res.(0), reg_v8h arg.(1))
  | Qmovn_u32 -> ins2 (UQXTN V4H_V4S) (reg_v4h res.(0), reg_v4s arg.(0))
  | Qmovn_u16 -> ins2 (UQXTN V8B_V8H) (reg_v8b res.(0), reg_v8h arg.(0))
  | Qmovn_high_u32 -> ins2 (UQXTN2 V8H_V4S) (reg_v8h res.(0), reg_v4s arg.(1))
  | Qmovn_high_u16 -> ins2 (UQXTN2 V16B_V8H) (reg_v16b res.(0), reg_v8h arg.(1))
  (* Vector pairwise operations *)
  | Paddq_f32 -> ins3 FADDP_vector (v4s_v4s_v4s i)
  | Paddq_f64 -> ins3 FADDP_vector (v2d_v2d_v2d i)
  | Paddq_s64 -> ins3 ADDP_vector (v2d_v2d_v2d i)
  | Paddq_s32 -> ins3 ADDP_vector (v4s_v4s_v4s i)
  | Paddq_s16 -> ins3 ADDP_vector (v8h_v8h_v8h i)
  | Paddq_s8 -> ins3 ADDP_vector (v16b_v16b_v16b i)
  (* Vector zip operations *)
  | Zip1_f32 ->
    ins3 ZIP1
      ( reg_v2s_of_float res.(0),
        reg_v2s_of_float arg.(0),
        reg_v2s_of_float arg.(1) )
  | Zip1q_s8 -> ins3 ZIP1 (v16b_v16b_v16b i)
  | Zip1q_s16 -> ins3 ZIP1 (v8h_v8h_v8h i)
  | Zip1q_f32 -> ins3 ZIP1 (v4s_v4s_v4s i)
  | Zip1q_f64 -> ins3 ZIP1 (v2d_v2d_v2d i)
  | Zip2q_s8 -> ins3 ZIP2 (v16b_v16b_v16b i)
  | Zip2q_s16 -> ins3 ZIP2 (v8h_v8h_v8h i)
  | Zip2q_f32 -> ins3 ZIP2 (v4s_v4s_v4s i)
  | Zip2q_f64 -> ins3 ZIP2 (v2d_v2d_v2d i)
  (* Vector shift operations - unsigned *)
  | Shlq_u64 -> ins3 USHL_vector (v2d_v2d_v2d i)
  | Shlq_u32 -> ins3 USHL_vector (v4s_v4s_v4s i)
  | Shlq_u16 -> ins3 USHL_vector (v8h_v8h_v8h i)
  | Shlq_u8 -> ins3 USHL_vector (v16b_v16b_v16b i)
  (* Vector shift operations - signed *)
  | Shlq_s64 -> ins3 SSHL_vector (v2d_v2d_v2d i)
  | Shlq_s32 -> ins3 SSHL_vector (v4s_v4s_v4s i)
  | Shlq_s16 -> ins3 SSHL_vector (v8h_v8h_v8h i)
  | Shlq_s8 -> ins3 SSHL_vector (v16b_v16b_v16b i)
  (* Vector multiply long *)
  | Mullq_s16 ->
    ins3 (SMULL_vector V4S_V4H)
      (reg_v4s res.(0), reg_v4h arg.(0), reg_v4h arg.(1))
  | Mullq_u16 ->
    ins3 (UMULL_vector V4S_V4H)
      (reg_v4s res.(0), reg_v4h arg.(0), reg_v4h arg.(1))
  | Mullq_high_s16 ->
    ins3 (SMULL2_vector V4S_V8H)
      (reg_v4s res.(0), reg_v8h arg.(0), reg_v8h arg.(1))
  | Mullq_high_u16 ->
    ins3 (UMULL2_vector V4S_V8H)
      (reg_v4s res.(0), reg_v8h arg.(0), reg_v8h arg.(1))
  (* Vector saturating arithmetic *)
  | Qaddq_s16 -> ins3 SQADD_vector (v8h_v8h_v8h i)
  | Qaddq_s8 -> ins3 SQADD_vector (v16b_v16b_v16b i)
  | Qaddq_u16 -> ins3 UQADD_vector (v8h_v8h_v8h i)
  | Qaddq_u8 -> ins3 UQADD_vector (v16b_v16b_v16b i)
  | Qsubq_s16 -> ins3 SQSUB_vector (v8h_v8h_v8h i)
  | Qsubq_s8 -> ins3 SQSUB_vector (v16b_v16b_v16b i)
  | Qsubq_u16 -> ins3 UQSUB_vector (v8h_v8h_v8h i)
  | Qsubq_u8 -> ins3 UQSUB_vector (v16b_v16b_v16b i)
  (* Vector shift by immediate *)
  | Shlq_n_u64 n ->
    let rd, rn = v2d_v2d i in
    ins3 SHL (rd, rn, O.shift_by_element_width_d n)
  | Shlq_n_u32 n ->
    let rd, rn = v4s_v4s i in
    ins3 SHL (rd, rn, O.shift_by_element_width_s n)
  | Shlq_n_u16 n ->
    let rd, rn = v8h_v8h i in
    ins3 SHL (rd, rn, O.shift_by_element_width_h n)
  | Shlq_n_u8 n ->
    let rd, rn = v16b_v16b i in
    ins3 SHL (rd, rn, O.shift_by_element_width_b n)
  | Shrq_n_u64 n ->
    let rd, rn = v2d_v2d i in
    ins3 USHR (rd, rn, O.shift_by_element_width_d n)
  | Shrq_n_u32 n ->
    let rd, rn = v4s_v4s i in
    ins3 USHR (rd, rn, O.shift_by_element_width_s n)
  | Shrq_n_u16 n ->
    let rd, rn = v8h_v8h i in
    ins3 USHR (rd, rn, O.shift_by_element_width_h n)
  | Shrq_n_u8 n ->
    let rd, rn = v16b_v16b i in
    ins3 USHR (rd, rn, O.shift_by_element_width_b n)
  | Shrq_n_s64 n ->
    let rd, rn = v2d_v2d i in
    ins3 SSHR (rd, rn, O.shift_by_element_width_d n)
  | Shrq_n_s32 n ->
    let rd, rn = v4s_v4s i in
    ins3 SSHR (rd, rn, O.shift_by_element_width_s n)
  | Shrq_n_s16 n ->
    let rd, rn = v8h_v8h i in
    ins3 SSHR (rd, rn, O.shift_by_element_width_h n)
  | Shrq_n_s8 n ->
    let rd, rn = v16b_v16b i in
    ins3 SSHR (rd, rn, O.shift_by_element_width_b n)
  (* Sign-extend lane to X register *)
  | Getq_lane_s32 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (SMOV (S_to_X, lane_idx)) (reg_x res.(0), reg_v4s arg.(0))
  | Getq_lane_s16 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (SMOV (H_to_X, lane_idx)) (reg_x res.(0), reg_v8h arg.(0))
  | Getq_lane_s8 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (SMOV (B_to_X, lane_idx)) (reg_x res.(0), reg_v16b arg.(0))
  (* Extract 64-bit lane *)
  (* CR mshinwell: investigate whether MOV could be used here instead of UMOV.
     This was present before the typed DSL refactoring. *)
  | Getq_lane_s64 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (UMOV (D, lane_idx)) (reg_x res.(0), reg_v2d arg.(0))
  (* Extract bytes from two vectors *)
  | Extq_u8 n ->
    ins4 EXT (reg_v16b res.(0), reg_v16b arg.(0), reg_v16b arg.(1), O.imm_six n)
  (* Compare against zero - floating-point *)
  | Cmpz_f32 c -> ins2 (FCM_zero c) (v4s_v4s i)
  | Cmpz_f64 c -> ins2 (FCM_zero c) (v2d_v2d i)
  (* Compare against zero - integer *)
  | Cmpz_s32 c -> ins2 (CM_zero (Simd_cond.create c)) (v4s_v4s i)
  | Cmpz_s64 c -> ins2 (CM_zero (Simd_cond.create c)) (v2d_v2d i)
  | Cmpz_s16 c -> ins2 (CM_zero (Simd_cond.create c)) (v8h_v8h i)
  | Cmpz_s8 c -> ins2 (CM_zero (Simd_cond.create c)) (v16b_v16b i)
  (* Float vector compare *)
  | Cmp_f32 ((EQ | GE | GT) as c) -> ins3 (FCM_register c) (v4s_v4s_v4s i)
  | Cmp_f64 ((EQ | GE | GT) as c) -> ins3 (FCM_register c) (v2d_v2d_v2d i)
  | Cmp_f32 (LT | LE | NE | CC | CS | LS | HI) ->
    Misc.fatal_error "Cmp_f32 LT/LE should be transformed in Simd_selection"
  | Cmp_f64 (LT | LE | NE | CC | CS | LS | HI) ->
    Misc.fatal_error "Cmp_f64 LT/LE should be transformed in Simd_selection"
  (* Scalar float min/max *)
  | Fmin_f32 -> ins3 FMIN (reg_s res.(0), reg_s arg.(0), reg_s arg.(1))
  | Fmax_f32 -> ins3 FMAX (reg_s res.(0), reg_s arg.(0), reg_s arg.(1))
  | Fmin_f64 -> ins3 FMIN (reg_d res.(0), reg_d arg.(0), reg_d arg.(1))
  | Fmax_f64 -> ins3 FMAX (reg_d res.(0), reg_d arg.(0), reg_d arg.(1))
  (* Scalar rounding *)
  | Round_f32 rm -> ins2 (FRINT (RM.create rm)) (reg_s res.(0), reg_s arg.(0))
  | Round_f64 rm -> ins2 (FRINT (RM.create rm)) (reg_d res.(0), reg_d arg.(0))
  (* Vector rounding *)
  | Roundq_f32 rm -> ins2 (FRINT_vector (RM.create rm)) (v4s_v4s i)
  | Roundq_f64 rm -> ins2 (FRINT_vector (RM.create rm)) (v2d_v2d i)
  (* Float to signed integer with rounding *)
  | Round_f32_s64 -> ins2 FCVTNS (reg_x res.(0), reg_s arg.(0))
  | Round_f64_s64 -> ins2 FCVTNS (reg_x res.(0), reg_d arg.(0))
  (* Integer vector compares *)
  | Cmp_s32 ((EQ | GE | GT) as c) ->
    ins3 (CM_register (Simd_cond.create c)) (v4s_v4s_v4s i)
  | Cmp_s64 ((EQ | GE | GT) as c) ->
    ins3 (CM_register (Simd_cond.create c)) (v2d_v2d_v2d i)
  | Cmp_s16 ((EQ | GE | GT) as c) ->
    ins3 (CM_register (Simd_cond.create c)) (v8h_v8h_v8h i)
  | Cmp_s8 ((EQ | GE | GT) as c) ->
    ins3 (CM_register (Simd_cond.create c)) (v16b_v16b_v16b i)
  | Cmp_s32 (LT | LE) | Cmp_s64 (LT | LE) | Cmp_s16 (LT | LE) | Cmp_s8 (LT | LE)
    ->
    Misc.fatal_error "Cmp_s LT/LE should be transformed in Simd_selection"
  (* Lane operations - insert from GP register *)
  | Setq_lane_s8 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (INS (B, lane_idx)) (reg_v16b res.(0), reg_w arg.(1))
  | Setq_lane_s16 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (INS (H, lane_idx)) (reg_v8h res.(0), reg_w arg.(1))
  | Setq_lane_s32 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (INS (S, lane_idx)) (reg_v4s res.(0), reg_w arg.(1))
  | Setq_lane_s64 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (INS (D, lane_idx)) (reg_v2d res.(0), reg_x arg.(1))
  (* Copy lane to lane *)
  | Copyq_laneq_s64 { src_lane; dst_lane } ->
    let lanes =
      Lane_index.Src_and_dest.create
        ~src:(Lane_index.create src_lane)
        ~dest:(Lane_index.create dst_lane)
    in
    ins2 (INS_V lanes) (reg_v2d res.(0), reg_v2d arg.(1))
  (* Duplicate lane *)
  | Dupq_lane_s8 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (DUP lane_idx) (v16b_v16b i)
  | Dupq_lane_s16 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (DUP lane_idx) (v8h_v8h i)
  | Dupq_lane_s32 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (DUP lane_idx) (v4s_v4s i)
  | Dupq_lane_s64 { lane } ->
    let lane_idx = Lane_index.create lane in
    ins2 (DUP lane_idx) (v2d_v2d i)
  (* Population count - CNT only works on 8-bit elements *)
  | Cntq_u8 -> ins2 CNT_vector (v16b_v16b i)
  (* Population count for 16-bit elements: CNT on bytes then UADDLP to sum
     pairs *)
  | Cntq_u16 ->
    let rd = reg_v8h res.(0) in
    let rs = reg_v16b arg.(0) in
    ins2 CNT_vector (rs, rs);
    ins2 UADDLP_vector (rd, rs)
  (* Two special cases for min/max scalar: generate a sequence that matches the
     weird semantics of amd64 instruction "minss", even when the flag [FPCR.AH]
     is not set. *)
  (* CR mshinwell for TheNumbat: the Min_scalar_f32/f64 and Max_scalar_f32/f64
     constructors should have more descriptive names to distinguish them from
     Fmin_f32/f64 and Fmax_f32/f64. *)
  | Min_scalar_f32 ->
    let rd = reg_s res.(0) in
    let rn = reg_s arg.(0) in
    let rm = reg_s arg.(1) in
    ins2 FCMP (rn, rm);
    ins4 FCSEL (rd, rn, rm, O.cond Cond.MI)
  | Min_scalar_f64 ->
    let rd = reg_d res.(0) in
    let rn = reg_d arg.(0) in
    let rm = reg_d arg.(1) in
    ins2 FCMP (rn, rm);
    ins4 FCSEL (rd, rn, rm, O.cond Cond.MI)
  | Max_scalar_f32 ->
    let rd = reg_s res.(0) in
    let rn = reg_s arg.(0) in
    let rm = reg_s arg.(1) in
    ins2 FCMP (rn, rm);
    ins4 FCSEL (rd, rn, rm, O.cond Cond.GT)
  | Max_scalar_f64 ->
    let rd = reg_d res.(0) in
    let rn = reg_d arg.(0) in
    let rm = reg_d arg.(1) in
    ins2 FCMP (rn, rm);
    ins4 FCSEL (rd, rn, rm, O.cond Cond.GT)

(* Record live pointers at call points *)

let compute_live_offset env live =
  let encode_reg_offset n = (n lsl 1) + 1 in
  let live_offset = ref [] in
  Reg.Set.iter
    (function
      | { typ = Val; loc = Reg r; _ } ->
        live_offset := encode_reg_offset (Regs.index_in_class r) :: !live_offset
      | { typ = Val; loc = Stack s; _ } as reg ->
        live_offset
          := Env.slot_offset env s (Stack_class.of_machtype reg.typ)
             :: !live_offset
      | { typ = Addr; _ } as r ->
        Misc.fatal_errorf "bad GC root %a" Printreg.reg r
      | { typ = Valx2; _ } as r ->
        (* CR mslater: (SIMD) arm64 *)
        Misc.fatal_errorf "Unexpected Valx2 type of reg %a" Printreg.reg r
      | { typ = Val; loc = Unknown; _ } as r ->
        Misc.fatal_errorf "Unknown location %a" Printreg.reg r
      | { typ =
            ( Int | Static_block | Code_pointer | Out_of_heap_data_pointer
            | Float | Float32 | Vec128 );
          _
        } ->
        ()
      | { typ = Vec256 | Vec512 | Mask; _ } ->
        Misc.fatal_error "arm64: got 256/512 bit vector or mask")
    live;
  !live_offset

let record_frame_label env live dbg =
  let lbl = Cmm.new_label () in
  (* CR sspies: Consider changing [record_frame_descr] to [Asm_label.t] instead
     of linear labels. *)
  record_frame_descr ~label:lbl ~frame_size:(Env.frame_size env)
    ~live_offset:(compute_live_offset env live)
    dbg;
  label_to_asm_label ~section:Text lbl

(* The instructions whose [dbg] is passed to this function (as [Dbg_other] or
   [Dbg_raise]) must be the ones for which the [*_dbg_in_frame_descr] functions
   of [Cfg_merge_blocks] return [true] (they defer to
   [Arch.operation_dbg_in_frame_descr] for specific operations): blocks
   differing only in debug info would otherwise be merged, making backtraces
   wrong. *)
let record_frame env live dbg =
  let lbl = record_frame_label env live dbg in
  D.define_label lbl

(* Misc debug info emission helpers *)

let file_emitter ~file_num ~file_name =
  D.file ~file_num:(Some file_num) ~file_name

let emit_debug_info ?discriminator dbg =
  Emitaux.emit_debug_info_gen ?discriminator dbg file_emitter D.loc

(* Record calls to the GC -- we've moved them out of the way *)

let emit_call_gc gc =
  labelled_ins1 gc.gc_lbl BL (runtime_function S.Predef.caml_call_gc);
  (* Record the frame descriptor here, where its return-address label is
     defined, so descriptors are recorded (and emitted) in increasing
     return-address order. Safe across the relaxation/sizing pass: that pass
     runs under [Emitaux.with_snapshot], which rolls back
     [frame_descriptors]. *)
  record_frame_descr ~label:gc.gc_frame_lbl ~frame_size:gc.gc_frame_size
    ~live_offset:gc.gc_live_offset gc.gc_frame_dbg;
  labelled_ins1
    (label_to_asm_label ~section:Text gc.gc_frame_lbl)
    B
    (local_label gc.gc_return_lbl)

(* Record calls to local stack reallocation *)

let emit_local_realloc lr =
  D.define_label lr.lr_lbl;
  emit_debug_info lr.lr_dbg;
  A.ins1 BL (runtime_function S.Predef.caml_call_local_realloc);
  A.ins1 B (local_label lr.lr_return_lbl)

(* Names of various instructions *)

let cond_for_comparison : integer_comparison -> Cond.t = function
  | Ceq -> EQ
  | Cne -> NE
  | Cle -> LE
  | Cge -> GE
  | Clt -> LT
  | Cgt -> GT
  | Cule -> LS
  | Cuge -> CS
  | Cult -> CC
  | Cugt -> HI

(* Decompose an integer constant into four 16-bit shifted fragments. Omit the
   fragments that are equal to "default" (16 zeros or 16 ones). *)

let decompose_int default n =
  let rec decomp n pos =
    if pos >= 64
    then []
    else
      let frag = Nativeint.logand n 0xFFFFn
      and rem = Nativeint.shift_right_logical n 16 in
      if Nativeint.equal frag default
      then decomp rem (pos + 16)
      else (frag, pos) :: decomp rem (pos + 16)
  in
  decomp n 0

(* Load an integer constant into a register *)

let emit_movk dst (f, p) =
  A.ins3 MOVK dst
    (O.imm_sixteen_of_nativeint f)
    (O.lsl_by_multiple_of_16_bits p)

let emit_intconst dst n =
  if Arm64_ast.Logical_immediates.is_logical_immediate n
  then A.ins3 ORR_immediate dst O.xzr (O.bitmask n)
  else
    let dz = decompose_int 0x0000n n and dn = decompose_int 0xFFFFn n in
    if List.length dz <= List.length dn
    then (
      match dz with
      | [] -> A.ins_mov_reg dst O.xzr
      | (f, p) :: l ->
        A.ins3 MOVZ dst
          (O.imm_sixteen_of_nativeint f)
          (O.optional_lsl_by_multiple_of_16_bits p);
        List.iter (emit_movk dst) l)
    else
      match dn with
      | [] -> A.ins3 MOVN dst (O.imm_sixteen 0) O.optional_none
      | (f, p) :: l ->
        let nf = Nativeint.logxor f 0xFFFFn in
        A.ins3 MOVN dst
          (O.imm_sixteen_of_nativeint nf)
          (O.optional_lsl_by_multiple_of_16_bits p);
        List.iter (emit_movk dst) l

(* Local stack reallocation *)

let emit_stack_realloc env =
  match Env.stack_realloc env with
  | None -> ()
  | Some
      { sc_label;
        sc_return;
        sc_max_frame_size_in_bytes;
        sc_frame;
        sc_cfa_offset
      } ->
    let lr = R.gp_encoding R.lr in
    let lr_saved = sc_frame && Env.contains_calls env in
    D.define_label sc_label;
    (* This code runs with the stack as it is at the stack check, which the CFI
       state left by the code emitted before it need not describe: start again
       from the state at the start of the function, which [fundecl]
       remembers. *)
    D.cfi_restore_state ();
    (* Needed even when the offset is 0: LLVM's assembler computes a later
       [.cfi_adjust_cfa_offset] from the offset in force before
       [.cfi_restore_state]. *)
    D.cfi_def_cfa_offset ~bytes:sc_cfa_offset;
    if lr_saved then D.cfi_offset ~reg:lr ~offset:(-8);
    (* Pass the desired stack space, measured in words, on the stack, since all
       of the argument-passing registers may be in use. It can exceed the 16-bit
       immediate of a single MOVZ, so use [emit_intconst] which decomposes it
       into MOVZ/MOVK fragments as needed. *)
    emit_intconst reg_x_tmp1
      (Nativeint.of_int
         (Config.stack_threshold + (sc_max_frame_size_in_bytes / 8)));
    (* Unless the prologue has saved it in the frame, the return address is in
       the link register. From the push to the pop, it is in the second word
       pushed instead. *)
    D.cfi_remember_state ();
    A.ins3 (STP X) reg_x_tmp1 O.lr (O.mem_pre_pair ~base:R.sp ~offset:(-16));
    D.cfi_adjust_cfa_offset ~bytes:16;
    if not lr_saved then D.cfi_offset ~reg:lr ~offset:(-(sc_cfa_offset + 8));
    A.ins1 BL (runtime_function S.Predef.caml_call_realloc_stack);
    A.ins3 (LDP X) reg_x_tmp1 O.lr (O.mem_post_pair ~base:R.sp ~offset:16);
    D.cfi_restore_state ();
    A.ins1 B (local_label sc_return)

(* Recognize float constants appropriate for FMOV dst, #fpimm instruction: "a
   normalized binary floating point encoding with 1 sign bit, 4 bits of fraction
   and a 3-bit exponent" *)

let is_immediate_float bits =
  let exp = (Int64.(to_int (shift_right_logical bits 52)) land 0x7FF) - 1023 in
  let mant = Int64.logand bits 0xF_FFFF_FFFF_FFFFL in
  exp >= -3 && exp <= 4
  && Int64.equal (Int64.logand mant 0xF_0000_0000_0000L) mant

let is_immediate_float32 bits =
  let exp = (Int32.(to_int (shift_right_logical bits 23)) land 0xFF) - 127 in
  let mant = Int32.logand bits 0x7F_FFFFl in
  exp >= -3 && exp <= 4 && Int32.equal (Int32.logand mant 0x78_0000l) mant

(* Adjust sp (up or down) by the given byte amount *)

let emit_stack_adjustment n =
  let m = abs n in
  assert (m < 0x1_000_000);
  let ml = m land 0xFFF and mh = m land 0xFFF_000 in
  if n < 0
  then (
    if mh <> 0 then A.ins4 SUB_immediate O.sp O.sp (O.imm mh) O.optional_none;
    if ml <> 0 then A.ins4 SUB_immediate O.sp O.sp (O.imm ml) O.optional_none)
  else (
    if mh <> 0 then A.ins4 ADD_immediate O.sp O.sp (O.imm mh) O.optional_none;
    if ml <> 0 then A.ins4 ADD_immediate O.sp O.sp (O.imm ml) O.optional_none);
  if n <> 0 then D.cfi_adjust_cfa_offset ~bytes:(-n)

(* The offset of the CFA from sp, with or without the frame of the function. *)
let cfa_offset env ~frame =
  if frame then Env.frame_size env else Env.stack_offset env

(* Emit the CFI rules of code that runs with the frame of the function, or
   without it, if the directives emitted so far describe the other state. The
   prologue saves the return address in the frame. *)
let emit_cfi_for_frame env frame =
  if not (Bool.equal frame (Env.cfi_frame env))
  then (
    Env.set_cfi_frame env frame;
    D.cfi_def_cfa_offset ~bytes:(cfa_offset env ~frame);
    if Env.contains_calls env
    then
      let reg = R.gp_encoding R.lr in
      if frame then D.cfi_offset ~reg ~offset:(-8) else D.cfi_restore ~reg)

(* An unwinder looks up the CFI rules of a frame at the address before its
   return address, which is in the call, unless the function called is marked as
   a signal frame: it then looks up the return address itself. The functions so
   marked are those with [CFI_SIGNAL_FRAME] in [runtime/arm64.S], and the calls
   to this function are kept in step with that file by hand. They follow the
   calls to such functions that can be the last instruction before a label,
   which are the calls to [caml_c_call], [caml_c_call_stack_args] and
   [caml_runstack]. [caml_raise_exn] and [caml_reraise_exn] are not marked on
   arm64, so a raise needs nothing.

   [next] is the instruction after the call. If the CFI rules change at the
   label that follows the call, which can only be after a call that does not
   return, a [nop] keeps the return address under the rules of the call. This
   guards only the directives that [emit_cfi_for_frame] emits at labels. The
   directive of an [Ladjust_stack_offset] that follows such a call, and the
   directives of the out-of-line code after the last instruction of a function,
   still take effect at the return address. *)
let rec keep_cfi_of_return_address env (next : Linear.instruction) =
  match next.desc with
  | Ladjust_stack_offset _ | Llabel_for_dwarf _ ->
    keep_cfi_of_return_address env next.next
  | Llabel_for_jump_target { label; is_loop_header = _ } -> (
    match Env.frame_at_label env label with
    | Some frame when not (Bool.equal frame (Env.cfi_frame env)) -> A.ins0 NOP
    | Some _ | None -> ())
  | Lend | Lprologue | Lepilogue_open | Lepilogue_close | Lop _ | Lcall_op _
  | Lreloadretaddr | Lreturn | Lbranch _ | Lcondbranch _ | Lcondbranch3 _
  | Lswitch _ | Lentertrap | Lpushtrap _ | Lpoptrap _ | Lraise _ | Lstackcheck _
    ->
    ()

(* Output add-immediate / sub-immediate / cmp-immediate instructions *)

let rec emit_addimm rd rs n =
  if n < 0
  then emit_subimm rd rs (-n)
  else if n <= 0xFFF
  then A.ins4 ADD_immediate rd rs (O.imm n) O.optional_none
  else (
    assert (n <= 0xFFF_FFF);
    let nl = n land 0xFFF and nh = n land 0xFFF_000 in
    A.ins4 ADD_immediate rd rs (O.imm nh) O.optional_none;
    if nl <> 0 then A.ins4 ADD_immediate rd rd (O.imm nl) O.optional_none)

and emit_subimm rd rs n =
  if n < 0
  then emit_addimm rd rs (-n)
  else if n <= 0xFFF
  then A.ins4 SUB_immediate rd rs (O.imm n) O.optional_none
  else (
    assert (n <= 0xFFF_FFF);
    let nl = n land 0xFFF and nh = n land 0xFFF_000 in
    A.ins4 SUB_immediate rd rs (O.imm nh) O.optional_none;
    if nl <> 0 then A.ins4 SUB_immediate rd rd (O.imm nl) O.optional_none)

let emit_cmpimm rs n =
  if n >= 0
  then A.ins_cmp rs (O.imm n) O.optional_none
  else A.ins_cmn rs (O.imm (-n)) O.optional_none

(* Helper functions for load/store with large stack offsets. When stack frames
   grow large, offsets can exceed the ARM64 immediate limits. For out-of-range
   offsets, we compute the address in x16 (reg_tmp1) and then perform the
   load/store. x16 (IP0) is safe as it's reserved for linker veneers and not
   allocated by the register allocator. *)

let emit_load_store_sp_offset instr reg offset =
  match O.mem_offset ~base:R.sp ~scale:8 ~offset with
  | Ok operand -> A.ins2 instr reg operand
  | Offset_out_of_range ->
    A.ins_mov_from_sp ~dst:reg_x_tmp1;
    emit_addimm reg_x_tmp1 reg_x_tmp1 offset;
    A.ins2 instr reg (H.mem reg_tmp1_base)

(* Eta-expand to preserve polymorphism over register width (X, W, LR) *)
let emit_ldr_sp_offset reg offset = emit_load_store_sp_offset LDR reg offset

let emit_str_sp_offset reg offset = emit_load_store_sp_offset STR reg offset

(* Generic load/store with stack register that handles large offsets. Works with
   any instruction (LDR, STR, LDR_simd_and_fp, STR_simd_and_fp). *)
let emit_stack_load_store env instr reg (r : Reg.t) =
  match Env.stack_operand env r with
  | Stack_operand operand -> A.ins2 instr reg operand
  | Stack_large_offset_sp { bytes } ->
    A.ins_mov_from_sp ~dst:reg_x_tmp1;
    emit_addimm reg_x_tmp1 reg_x_tmp1 bytes;
    A.ins2 instr reg (H.mem reg_tmp1_base)
  | Stack_large_offset_domainstate { bytes } ->
    A.ins_mov_reg reg_x_tmp1 (H.reg_x reg_domain_state_ptr);
    emit_addimm reg_x_tmp1 reg_x_tmp1 bytes;
    A.ins2 instr reg (H.mem reg_tmp1_base)

let emit_stack_ldr env reg r = emit_stack_load_store env LDR reg r

let emit_stack_str env reg r = emit_stack_load_store env STR reg r

(* Moves of 8- and 16-bit stack arguments. The store writes exactly the
   argument's width; instruction selection only creates these moves with a
   stack-slot destination, so every other shape is unexpected. *)
let emit_sized_move env ~str (src : Reg.t) (dst : Reg.t) =
  if not (Reg.same_loc src dst)
  then
    match src.loc, dst.loc with
    | Reg _, Stack _ -> emit_stack_load_store env str (H.reg_w src) dst
    | Reg _, Reg _ | Stack _, (Reg _ | Stack _) | _, Unknown | Unknown, _ ->
      Misc.fatal_errorf "Emit.emit_sized_move: unexpected move (%a to %a)"
        Printreg.reg src Printreg.reg dst

let emit_stack_ldr_simd_and_fp env reg r =
  emit_stack_load_store env LDR_simd_and_fp reg r

let emit_stack_str_simd_and_fp env reg r =
  emit_stack_load_store env STR_simd_and_fp reg r

(* Label a floating-point literal *)
let float32_literal env f = Env.find_or_add_float32_literal env f

let float_literal env f = Env.find_or_add_float_literal env f

let vec128_literal env f = Env.find_or_add_vec128_literal env f

(* Emit all pending literals *)
let emit_literals_list literals align emit_literal =
  if not (Misc.Stdlib.List.is_empty literals)
  then (
    if macosx
    then
      D.switch_to_section_raw
        ~names:["__TEXT"; "__literal" ^ Int.to_string align]
        ~flags:None
        ~args:[Int.to_string align ^ "byte_literals"]
        ~is_delayed:false
    else
      D.switch_to_section_raw
        ~names:[".rodata.cst" ^ Int.to_string align]
        ~flags:(Some "aM")
        ~args:["%progbits"; Int.to_string align]
        ~is_delayed:false;
    (* CR sspies: We set the internal section ref to Text here, because section
       ref does not support named text sections yet. Fix this when cleaning up
       the section mechanism. *)
    D.unsafe_set_internal_section_ref Text;
    D.align ~fill:Nop ~bytes:align;
    List.iter emit_literal literals)

let emit_float32_literal (f, lbl) =
  D.define_label lbl;
  D.float32_from_bits f;
  (* padding to 8 bytes *)
  D.int32 0xDEAD_BEEFl

let emit_float_literal (f, lbl) =
  D.define_label lbl;
  D.float64_from_bits f

let emit_vec128_literal (({ word0; word1 } : Cmm.vec128_bits), lbl) =
  D.define_label lbl;
  D.float64_from_bits word0;
  D.float64_from_bits word1

let emit_literals env =
  (* Align float32 literals to [size_float]=8 bytes, not 4. *)
  emit_literals_list (Env.float32_literals env) size_float emit_float32_literal;
  emit_literals_list (Env.float_literals env) size_float emit_float_literal;
  emit_literals_list (Env.vec128_literals env) size_vec128 emit_vec128_literal

(* Emit code to load the address of a symbol *)

let emit_load_symbol_addr dst s =
  (* Local symbols can use direct PC-relative addressing since they are defined
     in the same compilation unit and are emitted as labels (not linker
     symbols). Global symbols need GOT on macOS (always) or on Linux when
     building shared objects (dlcode). This matches x86-64 behavior in
     amd64/emit.ml. *)
  let dst_x = H.reg_x dst in
  if S.is_local s
  then (
    (* Local symbols are defined as labels, so reference them as labels. Use
       Text section since this is referencing code symbols. *)
    let lbl = L.create_label_for_local_symbol Text s in
    A.ins2 ADRP dst_x (label (Needs_reloc PAGE) lbl);
    A.ins4 ADD_immediate dst_x dst_x
      (label (Needs_reloc PAGE_OFF) lbl)
      O.optional_none)
  else if macosx || !Clflags.dlcode
  then (
    (* Global symbols need GOT on macOS or when building shared objects *)
    A.ins2 ADRP dst_x (symbol (Needs_reloc GOT_PAGE) s);
    A.ins2 LDR dst_x
      (H.mem_symbol_reg (H.gp_reg_of_reg dst)
         ~reloc:
           (Needs_reloc (if macosx then GOT_PAGE_OFF else GOT_LOWER_TWELVE))
         s))
  else (
    (* Global symbols without dlcode can use direct addressing *)
    A.ins2 ADRP dst_x (symbol (Needs_reloc PAGE) s);
    A.ins4 ADD_immediate dst_x dst_x
      (symbol (Needs_reloc PAGE_OFF) s)
      O.optional_none)

let cond_for_float_comparison : Cmm.float_comparison -> Float_cond.t = function
  | CFeq -> EQ
  | CFneq -> NE
  | CFlt -> CC
  | CFnlt -> CS
  | CFle -> LS
  | CFnle -> HI
  | CFgt -> GT
  | CFngt -> LE
  | CFge -> GE
  | CFnge -> LT

let cond_for_cset_for_float_comparison : Cmm.float_comparison -> Cond.t =
  function
  | CFeq -> EQ
  | CFneq -> NE
  | CFlt -> CC
  | CFnlt -> CS
  | CFle -> LS
  | CFnle -> HI
  | CFgt -> GT
  | CFngt -> LE
  | CFge -> GE
  | CFnge -> LT

(* Output the assembly code for an allocation. *)

let assembly_code_for_local_allocation0 ~n ~far ~res_reg =
  (* This must not use [env], as it is called from [emit_relaxed_instruction] *)
  let r = res_reg in
  A.ins2 LDR reg_x_tmp1 (H.domainstate_field Domain_local_limit);
  A.ins2 LDR r (H.domainstate_field Domain_local_sp);
  emit_subimm r r n;
  A.ins2 STR r (H.domainstate_field Domain_local_sp);
  A.ins_cmp_reg r reg_x_tmp1 O.optional_none;
  let lr_lbl = L.create Text in
  let lr_return_lbl = L.create Text in
  if not far
  then A.ins1 (B_cond (Branch_cond.Int LT)) (local_label lr_lbl)
  else (
    (* Invert the condition and branch over an unconditional branch, so the
       out-of-line reallocation block is reached via [B] (whose range we treat
       as unbounded) rather than the limited range of [B_cond]. *)
    A.ins1 (B_cond (Branch_cond.Int GE)) (local_label lr_return_lbl);
    A.ins1 B (local_label lr_lbl));
  D.define_label lr_return_lbl;
  A.ins2 LDR reg_x_tmp1 (H.domainstate_field Domain_local_top);
  A.ins4 ADD_shifted_register r r reg_x_tmp1 O.optional_none;
  A.ins4 ADD_immediate r r (O.imm 8) O.optional_none;
  lr_lbl, lr_return_lbl

let assembly_code_for_local_allocation env i ~n ~far =
  let lr_lbl, lr_return_lbl =
    assembly_code_for_local_allocation0 ~n ~far ~res_reg:(H.reg_x i.res.(0))
  in
  Env.add_local_realloc_site env { lr_lbl; lr_dbg = i.dbg; lr_return_lbl }

let assembly_code_for_fast_heap_allocation0 ~n ~far ~res_reg =
  (* This must not use [env], as it is called from [emit_relaxed_instruction] *)
  let gc_return_lbl = L.create Text in
  let gc_lbl = L.create Text in
  (* n is at most Max_young_whsize * 8, i.e. currently 0x808, so it is
     reasonable to assume n < 0x1_000. This makes the generated code simpler. *)
  assert (16 <= n && n < 0x1_000 && n land 0x7 = 0);
  A.ins2 LDR reg_x_tmp1 (H.domainstate_field Domain_young_limit);
  emit_subimm reg_x_alloc_ptr reg_x_alloc_ptr n;
  A.ins_cmp_reg reg_x_alloc_ptr reg_x_tmp1 O.optional_none;
  (if not far
   then A.ins1 (B_cond (Branch_cond.Int CC)) (local_label gc_lbl)
   else
     let lbl = L.create Text in
     A.ins1 (B_cond (Branch_cond.Int CS)) (local_label lbl);
     A.ins1 B (local_label gc_lbl);
     D.define_label lbl);
  labelled_ins4 gc_return_lbl ADD_immediate res_reg reg_x_alloc_ptr (O.imm 8)
    O.optional_none;
  gc_lbl, gc_return_lbl

let assembly_code_for_fast_heap_allocation env i ~n ~far ~dbginfo =
  let gc_frame_lbl = Cmm.new_label () in
  let gc_frame_size = Env.frame_size env in
  let gc_live_offset = compute_live_offset env i.live in
  let gc_lbl, gc_return_lbl =
    assembly_code_for_fast_heap_allocation0 ~n ~far ~res_reg:(H.reg_x i.res.(0))
  in
  Env.add_call_gc_site env
    { gc_lbl;
      gc_return_lbl;
      gc_frame_lbl;
      gc_frame_size;
      gc_live_offset;
      gc_frame_dbg = Dbg_alloc dbginfo
    }

let assembly_code_for_slow_heap_allocation env i ~n ~dbginfo =
  let lbl_frame = record_frame_label env i.live (Dbg_alloc dbginfo) in
  (match n with
  | 16 -> A.ins1 BL (runtime_function S.Predef.caml_alloc1)
  | 24 -> A.ins1 BL (runtime_function S.Predef.caml_alloc2)
  | 32 -> A.ins1 BL (runtime_function S.Predef.caml_alloc3)
  | _ ->
    emit_intconst reg_x_x8 (Nativeint.of_int n);
    A.ins1 BL (runtime_function S.Predef.caml_allocN));
  labelled_ins4 lbl_frame ADD_immediate
    (H.reg_x i.res.(0))
    reg_x_alloc_ptr (O.imm 8) O.optional_none

let assembly_code_for_allocation env i ~local ~n ~far ~dbginfo =
  if local
  then assembly_code_for_local_allocation env i ~n ~far
  else if Env.fastcode_flag env
  then assembly_code_for_fast_heap_allocation env i ~n ~far ~dbginfo
  else assembly_code_for_slow_heap_allocation env i ~n ~dbginfo

(* Output the assembly code for a poll. *)

let assembly_code_for_poll0 ~far ~return_label =
  (* This must not use [env], as it is called from [emit_relaxed_instruction] *)
  let gc_lbl = L.create Text in
  let gc_return_lbl =
    match return_label with None -> L.create Text | Some lbl -> lbl
  in
  (* same comparison as a heap allocation *)
  A.ins2 LDR reg_x_tmp1 (H.domainstate_field Domain_young_limit);
  A.ins_cmp_reg reg_x_alloc_ptr reg_x_tmp1 O.optional_none;
  (if not far
   then (
     match return_label with
     | None ->
       A.ins1 (B_cond (Branch_cond.Int CC)) (local_label gc_lbl);
       D.define_label gc_return_lbl
     | Some return_label ->
       A.ins1 (B_cond (Branch_cond.Int CS)) (local_label return_label);
       A.ins1 B (local_label gc_lbl))
   else
     match return_label with
     | None ->
       A.ins1 (B_cond (Branch_cond.Int CS)) (local_label gc_return_lbl);
       A.ins1 B (local_label gc_lbl);
       D.define_label gc_return_lbl
     | Some return_label ->
       let lbl = L.create Text in
       A.ins1 (B_cond (Branch_cond.Int CC)) (local_label lbl);
       A.ins1 B (local_label return_label);
       labelled_ins1 lbl B (local_label gc_lbl));
  gc_lbl, gc_return_lbl

let assembly_code_for_poll env i ~far ~return_label =
  let gc_frame_lbl = Cmm.new_label () in
  let gc_frame_size = Env.frame_size env in
  let gc_live_offset = compute_live_offset env i.live in
  let gc_lbl, gc_return_lbl = assembly_code_for_poll0 ~far ~return_label in
  Env.add_call_gc_site env
    { gc_lbl;
      gc_return_lbl;
      gc_frame_lbl;
      gc_frame_size;
      gc_live_offset;
      gc_frame_dbg = Dbg_alloc []
    }

(* Output the assembly code for a stack check. *)

let assembly_code_for_stack_check0 ~far ~max_frame_size_bytes =
  (* This must not use [env], as it is called from [emit_relaxed_instruction] *)
  (* Reached only with stack checks enabled; [emit_stack_probes] handles the
     disabled case and never needs the far/realloc machinery. *)
  assert (not Config.no_stack_checks);
  let sc_label = L.create Text and sc_return = L.create Text in
  let threshold_offset =
    (Domainstate.stack_ctx_words * 8) + Stack_check.stack_threshold_size
  in
  let f = max_frame_size_bytes + threshold_offset in
  A.ins2 LDR reg_x_tmp1 (H.domainstate_field Domain_current_stack);
  emit_addimm reg_x_tmp1 reg_x_tmp1 f;
  A.ins_cmp_reg O.sp reg_x_tmp1 O.optional_none;
  if not far
  then A.ins1 (B_cond (Branch_cond.Int CC)) (local_label sc_label)
  else (
    (* Invert the condition and branch over an unconditional branch, so the
       out-of-line reallocation block is reached via [B] (whose range we treat
       as unbounded) rather than the limited range of [B_cond]. *)
    A.ins1 (B_cond (Branch_cond.Int CS)) (local_label sc_return);
    A.ins1 B (local_label sc_label));
  D.define_label sc_return;
  sc_label, sc_return

(* When stack checks are disabled, probe the prospective stack frame at
   [Domainstate.stack_guard_stride]-byte strides so that a frame big enough to
   step over the stack's guard page faults. Each probe loads (and discards) into
   x16, a reserved temporary. *)
let emit_stack_probes ~max_frame_size_bytes =
  let stride = Domainstate.stack_guard_stride in
  assert (stride > 0 && max_frame_size_bytes >= stride);
  let full_pages = max_frame_size_bytes / stride in
  let probe_at offset =
    A.ins_mov_from_sp ~dst:reg_x_tmp1;
    if offset <> 0 then emit_subimm reg_x_tmp1 reg_x_tmp1 offset;
    A.ins2 LDR reg_x_tmp1 (H.mem reg_tmp1_base)
  in
  probe_at 0;
  let max_unrolled_pages = 4 in
  if full_pages <= max_unrolled_pages
  then
    for i = 1 to full_pages do
      probe_at (i * stride)
    done
  else (
    A.ins_mov_reg reg_x_tmp2 O.xzr;
    let loop = L.create Text in
    D.define_label loop;
    emit_addimm reg_x_tmp2 reg_x_tmp2 stride;
    A.ins_mov_from_sp ~dst:reg_x_tmp1;
    A.ins4 SUB_shifted_register reg_x_tmp1 reg_x_tmp1 reg_x_tmp2 O.optional_none;
    A.ins2 LDR reg_x_tmp1 (H.mem reg_tmp1_base);
    emit_cmpimm reg_x_tmp2 (full_pages * stride);
    A.ins1 (B_cond (Branch_cond.Int CC)) (local_label loop));
  if max_frame_size_bytes mod stride <> 0 then probe_at max_frame_size_bytes

let assembly_code_for_stack_check env ~far ~max_frame_size_bytes =
  if Config.no_stack_checks
  then emit_stack_probes ~max_frame_size_bytes
  else
    let sc_label, sc_return =
      assembly_code_for_stack_check0 ~far ~max_frame_size_bytes
    in
    let sc_frame = Env.cfi_frame env in
    Env.set_stack_realloc env
      { sc_label;
        sc_return;
        sc_max_frame_size_in_bytes = max_frame_size_bytes;
        sc_frame;
        sc_cfa_offset = cfa_offset env ~frame:sc_frame
      }

(* Output .text section directive, or named .text.caml.<name> if enabled. *)

let emit_named_text_section func_name =
  if !Clflags.function_sections
  then (
    (* CR sspies: Clean this up and add proper support for function sections in
       the new asm directives. *)
    let name = ".text.caml." ^ S.encode (S.create_global func_name) in
    D.switch_to_section_raw ~names:[name] ~flags:(Some "ax") ~args:["%progbits"]
      ~is_delayed:false;
    Emitaux.enter_code_section name;
    (* Warning: We set the internal section ref to Text here, because it
       currently does not supported named text sections. In the rest of this
       file, we pretend the section is called Text rather than the function
       specific text section. *)
    D.unsafe_set_internal_section_ref Text)
  else (
    D.text ();
    (* On Mach-O, [Delta_uleb128] evaluates cross-atom deltas via .set, so
       function boundaries need not break delta chains. *)
    Emitaux.enter_code_section ".text")

(* Emit code to load an emitted literal *)

let emit_load_literal dst lbl =
  let reloc : [`Twelve] Ast.Symbol.same_unit_or_reloc =
    if macosx then Needs_reloc PAGE_OFF else Needs_reloc LOWER_TWELVE
  in
  let addr = H.mem_label reg_tmp1_base ~reloc lbl in
  (* ADRP always needs a PAGE relocation on both platforms - the assembler
     cannot resolve page-aligned addresses until link time. On macOS this prints
     "label@PAGE"; on ELF it prints just "label" since the GNU assembler infers
     the relocation from the ADRP instruction. *)
  A.ins2 ADRP reg_x_tmp1 (label (Needs_reloc PAGE) lbl);
  match dst.typ with
  | Float -> A.ins2 LDR_simd_and_fp (H.reg_d dst) addr
  | Float32 -> A.ins2 LDR_simd_and_fp (H.reg_s dst) addr
  | Val | Int | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer ->
    A.ins2 LDR (H.reg_x dst) addr
  | Vec128 | Valx2 -> A.ins2 LDR_simd_and_fp (H.reg_q dst) addr
  | Vec256 | Vec512 | Mask ->
    Misc.fatal_errorf "emit_load_literal: unexpected vector or mask register %a"
      Printreg.reg dst

let move_between_distinct_locs env (src : Reg.t) (dst : Reg.t) =
  match src.typ, src.loc, dst.typ, dst.loc with
  | Float, Reg _, Float, Reg _ -> A.ins2 FMOV_fp (H.reg_d dst) (H.reg_d src)
  | Float32, Reg _, Float32, Reg _ -> A.ins2 FMOV_fp (H.reg_s dst) (H.reg_s src)
  | (Vec128 | Valx2), Reg _, (Vec128 | Valx2), Reg _ ->
    A.ins_mov_vector (H.reg_v16b_operand dst) (H.reg_v16b_operand src)
  | (Vec256 | Vec512 | Mask), _, _, _ | _, _, (Vec256 | Vec512 | Mask), _ ->
    Misc.fatal_error "arm64: got 256/512 bit vector or mask"
  | ( (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      Reg _,
      (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      Reg _ ) ->
    A.ins_mov_reg (H.reg_x dst) (H.reg_x src)
  | Float, Reg _, Float, Stack _ ->
    emit_stack_str_simd_and_fp env (H.reg_d src) dst
  | Float32, Reg _, Float32, Stack _ ->
    emit_stack_str_simd_and_fp env (H.reg_s src) dst
  | (Vec128 | Valx2), Reg _, (Vec128 | Valx2), Stack _ ->
    emit_stack_str_simd_and_fp env (H.reg_q src) dst
  | ( (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      Reg _,
      (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      Stack _ ) ->
    emit_stack_str env (H.reg_x src) dst
  | Float, Stack _, Float, Reg _ ->
    emit_stack_ldr_simd_and_fp env (H.reg_d dst) src
  | Float32, Stack _, Float32, Reg _ ->
    emit_stack_ldr_simd_and_fp env (H.reg_s dst) src
  | (Vec128 | Valx2), Stack _, (Vec128 | Valx2), Reg _ ->
    emit_stack_ldr_simd_and_fp env (H.reg_q dst) src
  | ( (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      Stack _,
      (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      Reg _ ) ->
    emit_stack_ldr env (H.reg_x dst) src
  | _, Stack _, _, Stack _ ->
    Misc.fatal_errorf "Illegal move between stack slots (%a to %a)\n"
      Printreg.reg src Printreg.reg dst
  | _, Unknown, _, (Reg _ | Stack _ | Unknown)
  | _, (Reg _ | Stack _), _, Unknown ->
    Misc.fatal_errorf
      "Illegal move with an unknown register location (%a to %a)\n" Printreg.reg
      src Printreg.reg dst
  | ( ( Float | Float32 | Vec128 | Int | Val | Addr | Static_block
      | Code_pointer | Out_of_heap_data_pointer | Valx2 ),
      (Reg _ | Stack _),
      _,
      _ ) ->
    Misc.fatal_errorf
      "Illegal move between registers of differing types (%a to %a)\n"
      Printreg.reg src Printreg.reg dst

let move env src dst =
  let distinct = not (Reg.same_loc src dst) in
  if distinct then move_between_distinct_locs env src dst

let emit_reinterpret_cast env (cast : Cmm.reinterpret_cast) i =
  let src = i.arg.(0) in
  let dst = i.res.(0) in
  let distinct = not (Reg.same_loc src dst) in
  match cast with
  | Int64_of_float -> A.ins2 FMOV_fp_to_gp_64 (H.reg_x dst) (H.reg_d src)
  | Float_of_int64 -> A.ins2 FMOV_gp_to_fp_64 (H.reg_d dst) (H.reg_x src)
  | Float32_of_int32 -> A.ins2 FMOV_gp_to_fp_32 (H.reg_s dst) (H.reg_w src)
  | Int32_of_float32 -> A.ins2 FMOV_fp_to_gp_32 (H.reg_w dst) (H.reg_s src)
  | Float32_of_float ->
    (* Reinterpret cast: copy lower 32 bits of Float to Float32 using 32-bit
       FMOV. We address the Float source as S to get its lower 32 bits. *)
    if distinct
    then (
      assert (Cmm.equal_machtype_component src.typ Float);
      assert (Cmm.equal_machtype_component dst.typ Float32);
      A.ins2 FMOV_fp (H.reg_s dst) (H.reg_s_of_float src))
  | Float_of_float32 ->
    (* Reinterpret cast: copy 32 bits of Float32 to lower 32 bits of Float using
       32-bit FMOV. We address the Float destination as S; ARM64 zeros the upper
       32 bits when writing to S. *)
    if distinct
    then (
      assert (Cmm.equal_machtype_component src.typ Float32);
      assert (Cmm.equal_machtype_component dst.typ Float);
      A.ins2 FMOV_fp (H.reg_s_of_float dst) (H.reg_s src))
  | V128_of_vec Vec128 ->
    if distinct
    then A.ins_mov_vector (H.reg_v16b_operand dst) (H.reg_v16b_operand src)
  | V128_of_vec (Vec256 | Vec512)
  | V256_of_vec _ | V512_of_vec _ | Mask_of_int64 | Int64_of_mask ->
    Misc.fatal_error "arm64: got 256/512 bit vector"
  | Int64_of_value | Int64_of_pointer | Value_of_int64 -> move env src dst

let emit_static_cast (cast : Cmm.static_cast) i =
  let dst = i.res.(0) in
  let src = i.arg.(0) in
  let distinct = not (Reg.same_loc src dst) in
  match cast with
  | Int64_of_float Float64 -> A.ins2 FCVTZS (H.reg_x dst) (H.reg_d src)
  | Int64_of_float Float32 -> A.ins2 FCVTZS (H.reg_x dst) (H.reg_s src)
  | Float_of_int64 Float64 -> A.ins2 SCVTF (H.reg_d dst) (H.reg_x src)
  | Float_of_int64 Float32 -> A.ins2 SCVTF (H.reg_s dst) (H.reg_x src)
  | Float_of_float32 -> A.ins2 FCVT (H.reg_d dst) (H.reg_s src)
  | Float32_of_float -> A.ins2 FCVT (H.reg_s dst) (H.reg_d src)
  | Scalar_of_v128 v -> (
    (* src is Vec128, dst depends on vector element type *)
    match v with
    | Int8x16 ->
      A.ins2 FMOV_fp_to_gp_32 (H.reg_w dst) (H.reg_s_of_vec128 src);
      A.ins_uxtb (H.reg_w dst) (H.reg_w dst)
    | Int16x8 ->
      A.ins2 FMOV_fp_to_gp_32 (H.reg_w dst) (H.reg_s_of_vec128 src);
      A.ins_uxth (H.reg_w dst) (H.reg_w dst)
    | Int32x4 -> A.ins2 FMOV_fp_to_gp_32 (H.reg_w dst) (H.reg_s_of_vec128 src)
    | Int64x2 -> A.ins2 FMOV_fp_to_gp_64 (H.reg_x dst) (H.reg_d_of_vec128 src)
    | Float16x8 -> Misc.fatal_error "float16 scalar type not supported"
    | Float32x4 ->
      if distinct then A.ins2 FMOV_fp (H.reg_s dst) (H.reg_s_of_vec128 src)
    | Float64x2 ->
      if distinct then A.ins2 FMOV_fp (H.reg_d dst) (H.reg_d_of_vec128 src))
  | V128_of_scalar v -> (
    (* dst is Vec128, src depends on vector element type *)
    match v with
    | Int8x16 -> A.ins2 FMOV_gp_to_fp_32 (H.reg_s_of_vec128 dst) (H.reg_w src)
    | Int16x8 -> A.ins2 FMOV_gp_to_fp_32 (H.reg_s_of_vec128 dst) (H.reg_w src)
    | Int32x4 -> A.ins2 FMOV_gp_to_fp_32 (H.reg_s_of_vec128 dst) (H.reg_w src)
    | Int64x2 -> A.ins2 FMOV_gp_to_fp_64 (H.reg_d_of_vec128 dst) (H.reg_x src)
    | Float16x8 -> Misc.fatal_error "float16 scalar type not supported"
    | Float32x4 ->
      if distinct then A.ins2 FMOV_fp (H.reg_s_of_vec128 dst) (H.reg_s src)
    | Float64x2 ->
      if distinct then A.ins2 FMOV_fp (H.reg_d_of_vec128 dst) (H.reg_d src))
  | V256_of_scalar _ | Scalar_of_v256 _ | V512_of_scalar _ | Scalar_of_v512 _ ->
    Misc.fatal_error "arm64: got 256/512 bit vector"

let emit_branch lbl =
  let lbl = label_to_asm_label ~section:Text lbl in
  A.ins1 B (local_label lbl)

let emit_condbranch arg tst lbl =
  let lbl = label_to_asm_label ~section:Text lbl |> local_label in
  match tst with
  | Itruetest -> A.ins2 CBNZ (H.reg_x arg.(0)) lbl
  | Ifalsetest -> A.ins2 CBZ (H.reg_x arg.(0)) lbl
  | Iinttest cmp ->
    A.ins_cmp_reg (H.reg_x arg.(0)) (H.reg_x arg.(1)) O.optional_none;
    A.ins1 (B_cond (Int (cond_for_comparison cmp))) lbl
  | Iinttest_imm (cmp, n) ->
    emit_cmpimm (H.reg_x arg.(0)) n;
    A.ins1 (B_cond (Int (cond_for_comparison cmp))) lbl
  | Ifloattest (Float64, cmp) ->
    A.ins2 FCMP (H.reg_d arg.(0)) (H.reg_d arg.(1));
    A.ins1 (B_cond (Float (cond_for_float_comparison cmp))) lbl
  | Ifloattest (Float32, cmp) ->
    let cond = cond_for_float_comparison cmp in
    A.ins2 FCMP (H.reg_s arg.(0)) (H.reg_s arg.(1));
    A.ins1 (B_cond (Float cond)) lbl
  | Ioddtest -> A.ins3 TBNZ (H.reg_x arg.(0)) (O.imm_six 0) lbl
  | Ieventest -> A.ins3 TBZ (H.reg_x arg.(0)) (O.imm_six 0) lbl

(* The guards of the coverage probes of the unit *)

(* CR mshinwell: remove this global state. [begin_assembly] should return the
   state of the emission of the unit, for [fundecl] and [end_assembly] to take
   as an argument, which requires passing it through [Asmgen]. *)
let sancov = ref (Emit_sancov.create ())

(* Output the assembly code for an instruction *)

let emit_instr env i =
  emit_debug_info i.dbg;
  match i.desc with
  | Lend -> ()
  | Lprologue ->
    assert (Env.prologue_required env);
    (* Shrink-wrap can place prologues in non-entry blocks. A Lepilogue_close on
       an adjacent path may have left the CFA offset in a wrong state. Since any
       prologue block is reachable only when stack_offset = 0 (guaranteed by
       can_place_prologues), the CFA is always sp here; reset it explicitly
       before the relative adjustments below. *)
    D.cfi_def_cfa_offset ~bytes:0;
    let n = Env.frame_size env in
    if n > 0 then emit_stack_adjustment (-n);
    if Env.contains_calls env
    then (
      D.cfi_offset ~reg:(R.gp_encoding R.lr) ~offset:(-8);
      emit_str_sp_offset O.lr (n - 8));
    Env.set_cfi_frame env true
  | Lepilogue_open ->
    let n = Env.frame_size env in
    if Env.contains_calls env then emit_ldr_sp_offset O.lr (n - 8);
    if n > 0 then emit_stack_adjustment n
  | Lepilogue_close ->
    let n = Env.frame_size env in
    if n > 0 then D.cfi_adjust_cfa_offset ~bytes:n
  | Lop (Intop_atomic _) ->
    Misc.fatal_errorf
      "emit_instr: builtins are not yet translated to atomics: %a"
      Printlinear.instr i
  | Lop (Reinterpret_cast cast) -> emit_reinterpret_cast env cast i
  | Lop (Static_cast cast) -> emit_static_cast cast i
  | Lop (Move | Spill | Reload) -> move env i.arg.(0) i.res.(0)
  | Lop (Specific Imove8) -> emit_sized_move env ~str:STRB i.arg.(0) i.res.(0)
  | Lop (Specific Imove16) -> emit_sized_move env ~str:STRH i.arg.(0) i.res.(0)
  | Lop (Specific Imove32) -> (
    let src = i.arg.(0) and dst = i.res.(0) in
    if not (Reg.same_loc src dst)
    then
      match src.loc, dst.loc with
      | Reg _, Reg _ -> A.ins_mov_reg_w (H.reg_w dst) (H.reg_w src)
      | Reg _, Stack _ -> emit_stack_str env (H.reg_w src) dst
      | Stack _, Reg _ -> emit_stack_ldr env (H.reg_w dst) src
      | Stack _, Stack _ | _, Unknown | Unknown, _ ->
        Misc.fatal_errorf "Emit.emit_instr: illegal Imove32 (%a to %a)"
          Printreg.reg src Printreg.reg dst)
  | Lop (Const_int n) -> emit_intconst (H.reg_x i.res.(0)) n
  | Lop (Const_float32 f) ->
    if Int32.equal f 0l
    then A.ins2 FMOV_gp_to_fp_32 (H.reg_s i.res.(0)) O.wzr
    else if is_immediate_float32 f
    then
      A.ins2 FMOV_scalar_immediate
        (H.reg_s i.res.(0))
        (O.imm_float (Int32.float_of_bits f))
    else
      (* float32 constants take up 8 bytes when we emit them with
         [float_literal] (see the conversion from int32 to int64 below). Thus,
         we load the lower half. Note that this is different from Cmm 32-bit
         floats ([Csingle]), which are emitted as 4-byte constants. *)
      let lbl = float32_literal env f in
      emit_load_literal i.res.(0) lbl
  | Lop (Const_float f) ->
    if Int64.equal f 0L
    then A.ins2 FMOV_gp_to_fp_64 (H.reg_d i.res.(0)) O.xzr
    else if is_immediate_float f
    then
      A.ins2 FMOV_scalar_immediate
        (H.reg_d i.res.(0))
        (O.imm_float (Int64.float_of_bits f))
    else
      let lbl = float_literal env f in
      emit_load_literal i.res.(0) lbl
  | Lop (Const_vec256 _ | Const_vec512 _ | Const_mask _) ->
    Misc.fatal_error "arm64: got 256/512 bit vector"
  | Lop (Const_vec128 ({ word0; word1 } as l)) -> (
    match word0, word1 with
    | 0x0000_0000_0000_0000L, 0x0000_0000_0000_0000L ->
      let dst = H.reg_v2d_operand i.res.(0) in
      A.ins2 MOVI dst (O.imm 0)
    | _ ->
      let lbl = vec128_literal env l in
      emit_load_literal i.res.(0) lbl)
  | Lop (Const_symbol s) ->
    emit_load_symbol_addr i.res.(0) (symbol_of_cmm_symbol s)
  | Lcall_op Lcall_ind ->
    A.ins1 BLR (H.reg_x i.arg.(0));
    record_frame env i.live (Dbg_other i.dbg)
  | Lcall_op (Lcall_imm { func }) ->
    A.ins1 BL (symbol (Needs_reloc CALL26) (symbol_of_cmm_symbol func));
    record_frame env i.live (Dbg_other i.dbg);
    (* The only signal frame that is called in this way. *)
    if String.equal func.sym_name "caml_runstack"
    then keep_cfi_of_return_address env i.next
  | Lcall_op Ltailcall_ind -> A.ins1 BR (H.reg_x i.arg.(0))
  | Lcall_op (Ltailcall_imm { func }) ->
    if String.equal func.sym_name (Env.function_name env)
    then
      match Env.tailrec_entry_point env with
      | None -> Misc.fatal_error "jump to missing tailrec entry point"
      | Some tailrec_entry_point -> A.ins1 B (local_label tailrec_entry_point)
    else A.ins1 B (symbol (Needs_reloc JUMP26) (symbol_of_cmm_symbol func))
  | Lcall_op (Lextcall { func; alloc; stack_ofs; ty_args; _ }) ->
    (* Fuse each fat-pointer argument, adding its offset register into its base
       register, as part of emitting the call itself: no GC safepoint can
       separate the addition from the call. *)
    let (_ : int) =
      List.fold_left
        (fun k (ty_arg : Cmm.exttype) ->
          match ty_arg with
          | XFat_pointer ->
            let rd = H.reg_x i.arg.(k) in
            let offset = i.arg.(k + 1) in
            (match offset.loc with
            | Reg _ ->
              A.ins4 ADD_shifted_register rd rd (H.reg_x offset) O.optional_none
            | Stack _ ->
              emit_stack_ldr env reg_x_tmp1 offset;
              A.ins4 ADD_shifted_register rd rd reg_x_tmp1 O.optional_none
            | Unknown ->
              Misc.fatal_error
                "Lextcall: fat-pointer offset has unknown location");
            k + 2
          | XInt | XInt8 | XInt16 | XInt32 | XInt64 | XMask | XFloat | XFloat32
          | XVec128 | XVec256 | XVec512 ->
            k + 1
          | XDummy_int | XDummy_float -> k)
        0 ty_args
    in
    if stack_ofs > 0
    then (
      A.ins_mov_from_sp ~dst:reg_stack_arg_begin;
      A.ins4 ADD_immediate reg_stack_arg_end O.sp
        (O.imm (Misc.align stack_ofs 16))
        O.optional_none;
      emit_load_symbol_addr reg_x8 (S.create_global func);
      A.ins1 BL (runtime_function S.Predef.caml_c_call_stack_args);
      record_frame env i.live (Dbg_other i.dbg);
      keep_cfi_of_return_address env i.next)
    else if alloc
    then (
      emit_load_symbol_addr reg_x8 (S.create_global func);
      A.ins1 BL (runtime_function S.Predef.caml_c_call);
      record_frame env i.live (Dbg_other i.dbg);
      keep_cfi_of_return_address env i.next)
    else (
      (* Store OCaml stack pointer in x19, a callee-save register that the C
         call will preserve. We used to use x29 (frame pointer) here, but
         caml_start_program leaves it pointing to its C stack for the unwinder,
         so it can't be clobbered here. *)
      A.ins_mov_from_sp ~dst:reg_x_extcall_saved_sp;
      D.cfi_remember_state ();
      D.cfi_def_cfa_register
        ~reg:(Int.to_string (H.gp_x_dwarf_encoding reg_x_extcall_saved_sp));
      A.ins2 LDR reg_x_tmp1 (H.domainstate_field Domain_c_stack);
      A.ins_mov_to_sp ~src:reg_x_tmp1;
      A.ins1 BL (symbol (Needs_reloc CALL26) (S.create_global func));
      A.ins_mov_to_sp ~src:reg_x_extcall_saved_sp;
      D.cfi_restore_state ())
  | Lop (Stackoffset n) ->
    assert (n mod 16 = 0);
    emit_stack_adjustment (-n);
    Env.set_stack_offset env (Env.stack_offset env + n)
  | Lop (Load { memory_chunk; addressing_mode; is_atomic; _ }) -> (
    assert (
      Cmm.equal_memory_chunk memory_chunk Word_int
      || Cmm.equal_memory_chunk memory_chunk Word_val
      || Cmm.equal_memory_chunk memory_chunk Word_static_block
      || Cmm.equal_memory_chunk memory_chunk Word_code_pointer
      || Cmm.equal_memory_chunk memory_chunk Word_out_of_heap_data_pointer
      || not is_atomic);
    let dst = i.res.(0) in
    let base =
      match addressing_mode with
      | Iindexed _ -> i.arg.(0)
      | Ibased (s, ofs) ->
        assert (not !Clflags.dlcode);
        (* see selection_utils.ml *)
        A.ins2 ADRP reg_x_tmp1
          (symbol_or_label_for_data ~offset:ofs (Needs_reloc PAGE) s);
        reg_tmp1
    in
    let addressing = H.addressing addressing_mode base in
    match memory_chunk with
    | Byte_unsigned -> A.ins2 LDRB (H.reg_w dst) addressing
    | Byte_signed -> A.ins2 LDRSB (H.reg_x dst) addressing
    | Sixteen_unsigned -> A.ins2 LDRH (H.reg_w dst) addressing
    | Sixteen_signed -> A.ins2 LDRSH (H.reg_x dst) addressing
    | Thirtytwo_unsigned -> A.ins2 LDR (H.reg_w dst) addressing
    | Thirtytwo_signed -> A.ins2 LDRSW (H.reg_x dst) addressing
    | Single { reg = Float64 } ->
      A.ins2 LDR_simd_and_fp reg_s7 addressing;
      A.ins2 FCVT (H.reg_d dst) reg_s7
    | Word_int | Word_static_block | Word_code_pointer
    | Word_out_of_heap_data_pointer | Word_val ->
      if is_atomic
      then (
        assert (
          match addressing_mode with
          | Iindexed v -> Validated_mem_offset.offset v = 0
          | Ibased _ -> false);
        A.ins0 (DMB ISHLD);
        A.ins2 LDAR (H.reg_x dst) (H.mem (H.gp_reg_of_reg i.arg.(0))))
      else A.ins2 LDR (H.reg_x dst) addressing
    | Double -> A.ins2 LDR_simd_and_fp (H.reg_d dst) addressing
    | Single { reg = Float32 } ->
      A.ins2 LDR_simd_and_fp (H.reg_s dst) addressing
    | Onetwentyeight_aligned -> A.ins2 LDR_simd_and_fp (H.reg_q dst) addressing
    | Onetwentyeight_unaligned ->
      (match addressing_mode with
      | Iindexed v ->
        let n = Validated_mem_offset.offset v in
        emit_addimm reg_x_tmp1 (H.reg_x i.arg.(0)) n
      | Ibased (s, offset) ->
        assert (not !Clflags.dlcode);
        (* see selection_utils.ml *)
        A.ins2 ADRP reg_x_tmp1
          (symbol_or_label_for_data ~offset (Needs_reloc PAGE) s);
        A.ins4 ADD_immediate reg_x_tmp1 reg_x_tmp1
          (symbol_or_label_for_data ~offset (Needs_reloc LOWER_TWELVE) s)
          O.optional_none);
      A.ins2 LDR_simd_and_fp (H.reg_q dst) (H.mem reg_tmp1_base)
    | Word_mask | Twofiftysix_aligned | Twofiftysix_unaligned
    | Fivetwelve_aligned | Fivetwelve_unaligned ->
      Misc.fatal_error "arm64: got 256/512 bit vector or mask")
  | Lop (Store (size, addr, assignment)) -> (
    (* NB: assignments other than Word_(int/val/code_pointer/etc.) do not follow
       the Multicore OCaml memory model and so do not emit a barrier *)
    let src = i.arg.(0) in
    let base =
      match addr with
      | Iindexed _ -> i.arg.(1)
      | Ibased (s, ofs) ->
        assert (not !Clflags.dlcode);
        A.ins2 ADRP reg_x_tmp1
          (symbol_or_label_for_data ~offset:ofs (Needs_reloc PAGE) s);
        reg_tmp1
    in
    let addressing = H.addressing addr base in
    match size with
    | Byte_unsigned | Byte_signed -> A.ins2 STRB (H.reg_w src) addressing
    | Sixteen_unsigned | Sixteen_signed -> A.ins2 STRH (H.reg_w src) addressing
    | Thirtytwo_unsigned | Thirtytwo_signed ->
      A.ins2 STR (H.reg_w src) addressing
    | Single { reg = Float64 } ->
      A.ins2 FCVT reg_s7 (H.reg_d src);
      A.ins2 STR_simd_and_fp reg_s7 addressing
    | Word_int | Word_static_block | Word_code_pointer
    | Word_out_of_heap_data_pointer | Word_val ->
      (* memory model barrier for non-initializing store *)
      if assignment then A.ins0 (DMB ISHLD);
      A.ins2 STR (H.reg_x src) addressing
    | Double -> A.ins2 STR_simd_and_fp (H.reg_d src) addressing
    | Single { reg = Float32 } ->
      A.ins2 STR_simd_and_fp (H.reg_s src) addressing
    | Onetwentyeight_aligned -> A.ins2 STR_simd_and_fp (H.reg_q src) addressing
    | Onetwentyeight_unaligned -> (
      match addr with
      | Iindexed v ->
        let n = Validated_mem_offset.offset v in
        emit_addimm reg_x_tmp1 (H.reg_x i.arg.(1)) n;
        A.ins2 STR_simd_and_fp (H.reg_q src) (H.mem reg_tmp1_base)
      | Ibased (s, offset) ->
        assert (not !Clflags.dlcode);
        (* see selection_utils.ml *)
        A.ins2 ADRP reg_x_tmp1
          (symbol_or_label_for_data ~offset (Needs_reloc PAGE) s);
        A.ins4 ADD_immediate reg_x_tmp1 reg_x_tmp1
          (symbol_or_label_for_data ~offset (Needs_reloc LOWER_TWELVE) s)
          O.optional_none;
        A.ins2 STR_simd_and_fp (H.reg_q src) (H.mem reg_tmp1_base))
    | Word_mask | Twofiftysix_aligned | Twofiftysix_unaligned
    | Fivetwelve_aligned | Fivetwelve_unaligned ->
      Misc.fatal_error "arm64: got 256/512 bit vector or mask")
  | Lop (Alloc { bytes = n; dbginfo; mode = Heap }) ->
    assembly_code_for_allocation env i ~n ~local:false ~far:false ~dbginfo
  | Lop (Specific (Ifar_alloc { bytes = n; dbginfo; mode })) ->
    assembly_code_for_allocation env i ~n
      ~local:(Cmm.Alloc_mode.is_local mode)
      ~far:true ~dbginfo
  | Lop (Alloc { bytes = n; dbginfo; mode = Local }) ->
    assembly_code_for_allocation env i ~n ~local:true ~far:false ~dbginfo
  | Lop Begin_region ->
    A.ins2 LDR (H.reg_x i.res.(0)) (H.domainstate_field Domain_local_sp)
  | Lop End_region ->
    A.ins2 STR (H.reg_x i.arg.(0)) (H.domainstate_field Domain_local_sp)
  | Lop Poll -> assembly_code_for_poll env i ~far:false ~return_label:None
  | Lop Pause -> A.ins0 YIELD
  | Lop (Specific Ifar_poll) ->
    assembly_code_for_poll env i ~far:true ~return_label:None
  | Lop (Intop_imm (Iadd, n)) ->
    emit_addimm (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) n
  | Lop (Intop_imm (Isub, n)) ->
    emit_subimm (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) n
  | Lop (Intop (Icomp cmp)) ->
    A.ins_cmp_reg (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1)) O.optional_none;
    A.ins_cset (H.reg_x i.res.(0)) (cond_for_comparison cmp)
  | Lop (Floatop (Float64, Icompf cmp)) ->
    let cond = cond_for_cset_for_float_comparison cmp in
    A.ins2 FCMP (H.reg_d i.arg.(0)) (H.reg_d i.arg.(1));
    A.ins_cset (H.reg_x i.res.(0)) cond
  | Lop (Floatop (Float32, Icompf cmp)) ->
    let cond = cond_for_cset_for_float_comparison cmp in
    A.ins2 FCMP (H.reg_s i.arg.(0)) (H.reg_s i.arg.(1));
    A.ins_cset (H.reg_x i.res.(0)) cond
  | Lop (Intop_imm (Icomp cmp, n)) ->
    emit_cmpimm (H.reg_x i.arg.(0)) n;
    A.ins_cset (H.reg_x i.res.(0)) (cond_for_comparison cmp)
  | Lop (Intop (Imod { signed })) ->
    A.ins3
      (if signed then SDIV else UDIV)
      reg_x_tmp1
      (H.reg_x i.arg.(0))
      (H.reg_x i.arg.(1));
    A.ins4 MSUB
      (H.reg_x i.res.(0))
      reg_x_tmp1
      (H.reg_x i.arg.(1))
      (H.reg_x i.arg.(0))
  | Lop (Intop (Imulh { signed = true })) ->
    A.ins3 SMULH (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1))
  | Lop (Intop (Imulh { signed = false })) ->
    A.ins3 UMULH (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1))
  | Lop (Int128op _) ->
    (* CR mslater: restore after the arm DSL is merged *)
    Misc.fatal_error "arm64: got int128 op"
  | Lop (Intop Ipopcnt) ->
    if !Arch.feat_cssc
    then A.ins2 CNT (H.reg_x i.res.(0)) (H.reg_x i.arg.(0))
    else (
      A.ins2 FMOV_gp_to_fp_64 reg_d7 (H.reg_x i.arg.(0));
      A.ins2 CNT_vector reg_v8b_7 reg_v8b_7;
      A.ins2 ADDV reg_b7 reg_v8b_7;
      A.ins2 FMOV_fp_to_gp_64 (H.reg_x i.res.(0)) reg_d7)
  | Lop (Intop Ictz) ->
    (* [ctz Rd, Rn] is optionally supported from Armv8.7, but rbit and clz are
       supported in all ARMv8 CPUs. *)
    if !Arch.feat_cssc
    then A.ins2 CTZ (H.reg_x i.res.(0)) (H.reg_x i.arg.(0))
    else (
      A.ins2 RBIT (H.reg_x i.res.(0)) (H.reg_x i.arg.(0));
      A.ins2 CLZ (H.reg_x i.res.(0)) (H.reg_x i.res.(0)))
  | Lop (Intop Iclz) -> A.ins2 CLZ (H.reg_x i.res.(0)) (H.reg_x i.arg.(0))
  | Lop (Intop Inot) -> A.ins_mvn (H.reg_x i.res.(0)) (H.reg_x i.arg.(0))
  | Lop (Intop Iand) ->
    let rd, rn, rm = H.reg_x i.res.(0), H.reg_x i.arg.(0), H.reg_x i.arg.(1) in
    A.ins4 AND_shifted_register rd rn rm O.optional_none
  | Lop (Intop Ior) ->
    let rd, rn, rm = H.reg_x i.res.(0), H.reg_x i.arg.(0), H.reg_x i.arg.(1) in
    A.ins4 ORR_shifted_register rd rn rm O.optional_none
  | Lop (Intop Ixor) ->
    let rd, rn, rm = H.reg_x i.res.(0), H.reg_x i.arg.(0), H.reg_x i.arg.(1) in
    A.ins4 EOR_shifted_register rd rn rm O.optional_none
  | Lop (Intop Ilsl) ->
    A.ins3 LSLV (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1))
  | Lop (Intop Ilsr) ->
    A.ins3 LSRV (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1))
  | Lop (Intop Iasr) ->
    A.ins3 ASRV (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1))
  | Lop (Intop Iadd) ->
    let rd, rn, rm = H.reg_x i.res.(0), H.reg_x i.arg.(0), H.reg_x i.arg.(1) in
    A.ins4 ADD_shifted_register rd rn rm O.optional_none
  | Lop (Intop Isub) ->
    let rd, rn, rm = H.reg_x i.res.(0), H.reg_x i.arg.(0), H.reg_x i.arg.(1) in
    A.ins4 SUB_shifted_register rd rn rm O.optional_none
  | Lop (Intop Imul) ->
    A.ins_mul (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1))
  | Lop (Intop (Idiv { signed })) ->
    A.ins3
      (if signed then SDIV else UDIV)
      (H.reg_x i.res.(0))
      (H.reg_x i.arg.(0))
      (H.reg_x i.arg.(1))
  | Lop (Intop_imm (Iand, n)) ->
    let rd, rn = H.reg_x i.res.(0), H.reg_x i.arg.(0) in
    A.ins3 AND_immediate rd rn (O.bitmask (Nativeint.of_int n))
  | Lop (Intop_imm (Ior, n)) ->
    let rd, rn = H.reg_x i.res.(0), H.reg_x i.arg.(0) in
    A.ins3 ORR_immediate rd rn (O.bitmask (Nativeint.of_int n))
  | Lop (Intop_imm (Ixor, n)) ->
    let rd, rn = H.reg_x i.res.(0), H.reg_x i.arg.(0) in
    A.ins3 EOR_immediate rd rn (O.bitmask (Nativeint.of_int n))
  | Lop (Intop_imm (Ilsl, shift_in_bits)) ->
    A.ins_lsl_immediate (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) ~shift_in_bits
  | Lop (Intop_imm (Ilsr, shift_in_bits)) ->
    A.ins_lsr_immediate (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) ~shift_in_bits
  | Lop (Intop_imm (Iasr, shift_in_bits)) ->
    A.ins_asr_immediate (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)) ~shift_in_bits
  | Lop
      (Intop_imm
         ((Imul | Idiv _ | Inot | Iclz | Ictz | Ipopcnt | Imod _ | Imulh _), _))
    ->
    Misc.fatal_errorf "emit_instr: immediate operand not supported for %a"
      Printlinear.instr i
  | Lop (Specific Isqrtf) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(0) with
    | S_regs (rd, rn, _) -> A.ins2 FSQRT rd rn
    | D_regs (rd, rn, _) -> A.ins2 FSQRT rd rn)
  | Lop (Floatop ((Float32 | Float64), Iabsf)) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(0) with
    | S_regs (rd, rn, _) -> A.ins2 FABS rd rn
    | D_regs (rd, rn, _) -> A.ins2 FABS rd rn)
  | Lop (Floatop ((Float32 | Float64), Inegf)) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(0) with
    | S_regs (rd, rn, _) -> A.ins2 FNEG rd rn
    | D_regs (rd, rn, _) -> A.ins2 FNEG rd rn)
  | Lop (Floatop ((Float32 | Float64), Iaddf)) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(1) with
    | S_regs (rd, rn, rm) -> A.ins3 FADD rd rn rm
    | D_regs (rd, rn, rm) -> A.ins3 FADD rd rn rm)
  | Lop (Floatop ((Float32 | Float64), Isubf)) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(1) with
    | S_regs (rd, rn, rm) -> A.ins3 FSUB rd rn rm
    | D_regs (rd, rn, rm) -> A.ins3 FSUB rd rn rm)
  | Lop (Floatop ((Float32 | Float64), Imulf)) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(1) with
    | S_regs (rd, rn, rm) -> A.ins3 FMUL rd rn rm
    | D_regs (rd, rn, rm) -> A.ins3 FMUL rd rn rm)
  | Lop (Floatop ((Float32 | Float64), Idivf)) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(1) with
    | S_regs (rd, rn, rm) -> A.ins3 FDIV rd rn rm
    | D_regs (rd, rn, rm) -> A.ins3 FDIV rd rn rm)
  | Lop (Specific Inegmulf) -> (
    match H.reg_fp_operand_3 i.res.(0) i.arg.(0) i.arg.(1) with
    | S_regs (rd, rn, rm) -> A.ins3 FNMUL rd rn rm
    | D_regs (rd, rn, rm) -> A.ins3 FNMUL rd rn rm)
  | Lop (Specific Imuladdf) -> (
    match H.reg_fp_operand_4 i.res.(0) i.arg.(1) i.arg.(2) i.arg.(0) with
    | S_regs (rd, rn, rm, ra) -> A.ins4 FMADD rd rn rm ra
    | D_regs (rd, rn, rm, ra) -> A.ins4 FMADD rd rn rm ra)
  | Lop (Specific Inegmuladdf) -> (
    match H.reg_fp_operand_4 i.res.(0) i.arg.(1) i.arg.(2) i.arg.(0) with
    | S_regs (rd, rn, rm, ra) -> A.ins4 FNMADD rd rn rm ra
    | D_regs (rd, rn, rm, ra) -> A.ins4 FNMADD rd rn rm ra)
  | Lop (Specific Imulsubf) -> (
    match H.reg_fp_operand_4 i.res.(0) i.arg.(1) i.arg.(2) i.arg.(0) with
    | S_regs (rd, rn, rm, ra) -> A.ins4 FMSUB rd rn rm ra
    | D_regs (rd, rn, rm, ra) -> A.ins4 FMSUB rd rn rm ra)
  | Lop (Specific Inegmulsubf) -> (
    match H.reg_fp_operand_4 i.res.(0) i.arg.(1) i.arg.(2) i.arg.(0) with
    | S_regs (rd, rn, rm, ra) -> A.ins4 FNMSUB rd rn rm ra
    | D_regs (rd, rn, rm, ra) -> A.ins4 FNMSUB rd rn rm ra)
  | Lop Opaque ->
    assert (Array.equal (fun a b -> Reg.equal_location a.loc b.loc) i.arg i.res)
  | Lop (Specific (Ishiftarith (op, shift))) ->
    let rd, rn, rm = H.reg_x i.res.(0), H.reg_x i.arg.(0), H.reg_x i.arg.(1) in
    let emit_shift_arith instr kind amount =
      A.ins4 instr rd rn rm (O.optional_shift ~kind ~amount)
    in
    let instr : _ I.t =
      match op with
      | Ishiftadd -> ADD_shifted_register
      | Ishiftsub -> SUB_shifted_register
    in
    if shift >= 0
    then emit_shift_arith instr LSL shift
    else emit_shift_arith instr ASR (-shift)
  | Lop (Specific Imuladd) ->
    let rd, rn, rm, ra = i.res.(0), i.arg.(0), i.arg.(1), i.arg.(2) in
    A.ins4 MADD (H.reg_x rd) (H.reg_x rn) (H.reg_x rm) (H.reg_x ra)
  | Lop (Specific Imulsub) ->
    let rd, rn, rm, ra = i.res.(0), i.arg.(0), i.arg.(1), i.arg.(2) in
    A.ins4 MSUB (H.reg_x rd) (H.reg_x rn) (H.reg_x rm) (H.reg_x ra)
  | Lop (Specific (Ibswap { bitwidth })) -> (
    match bitwidth with
    | Sixteen ->
      let res_w = H.reg_w i.res.(0) in
      A.ins2 REV16 res_w (H.reg_w i.arg.(0));
      A.ins4 UBFM res_w res_w (O.imm_six 0) (O.imm_six 15)
    | Thirtytwo -> A.ins2 REV (H.reg_w i.res.(0)) (H.reg_w i.arg.(0))
    | Sixtyfour -> A.ins2 REV (H.reg_x i.res.(0)) (H.reg_x i.arg.(0)))
  | Lop (Specific (Isignext size)) ->
    let rd, rn = H.reg_x i.res.(0), H.reg_x i.arg.(0) in
    A.ins4 SBFM rd rn (O.imm_six 0) (O.imm_six (size - 1))
  | Lop (Specific (Isimd simd)) -> simd_instr simd i
  | Lop (Name_for_debugger _) -> ()
  | Lcall_op (Lprobe _) ->
    Misc.fatal_error "Optimized probes not supported on arm64."
  | Lop (Probe_is_enabled { name; enabled_at_init }) ->
    let semaphore_sym =
      Probe_emission.find_or_add_semaphore name enabled_at_init i.dbg
    in
    (* Load address of the semaphore symbol *)
    emit_load_symbol_addr reg_tmp1 (S.create_global semaphore_sym);
    (* Load unsigned 2-byte integer value from offset 2 *)
    A.ins2 LDRH
      (H.reg_w i.res.(0))
      (Validated_mem_offset.to_operand ~base:reg_tmp1_base
         Validated_mem_offset.probe_semaphore_offset);
    (* Compare with 0 and set result to 1 if non-zero, 0 if zero *)
    A.ins_cmp (H.reg_w i.res.(0)) (O.imm 0) O.optional_none;
    A.ins_cset (H.reg_x i.res.(0)) Cond.NE
  | Lop Dls_get ->
    A.ins2 LDR (H.reg_x i.res.(0)) (H.domainstate_field Domain_dls_state)
  | Lop Tls_get ->
    A.ins2 LDR (H.reg_x i.res.(0)) (H.domainstate_field Domain_tls_state)
  | Lop Domain_index ->
    A.ins2 LDR (H.reg_x i.res.(0)) (H.domainstate_field Domain_id)
  | Lop Thread_self_id ->
    A.ins2 LDR (H.reg_x i.res.(0)) (H.domainstate_field Domain_thread_id)
  | Lop (Csel tst) -> (
    let len = Array.length i.arg in
    let ifso = i.arg.(len - 2) in
    let ifnot = i.arg.(len - 1) in
    if Reg.same_loc ifso ifnot
    then move env ifso i.res.(0)
    else
      let res_x = H.reg_x i.res.(0) in
      match tst with
      | Itruetest ->
        A.ins_cmp (H.reg_x i.arg.(0)) (O.imm 0) O.optional_none;
        A.ins4 CSEL res_x (H.reg_x i.arg.(1)) (H.reg_x i.arg.(2)) (O.cond NE)
      | Ifalsetest ->
        A.ins_cmp (H.reg_x i.arg.(0)) (O.imm 0) O.optional_none;
        A.ins4 CSEL res_x (H.reg_x i.arg.(1)) (H.reg_x i.arg.(2)) (O.cond EQ)
      | Iinttest cmp ->
        let cond = cond_for_comparison cmp in
        A.ins_cmp_reg (H.reg_x i.arg.(0)) (H.reg_x i.arg.(1)) O.optional_none;
        A.ins4 CSEL res_x (H.reg_x i.arg.(2)) (H.reg_x i.arg.(3)) (O.cond cond)
      | Iinttest_imm (cmp, n) ->
        let cond = cond_for_comparison cmp in
        emit_cmpimm (H.reg_x i.arg.(0)) n;
        A.ins4 CSEL res_x (H.reg_x i.arg.(1)) (H.reg_x i.arg.(2)) (O.cond cond)
      | Ifloattest ((Float32 | Float64), cmp) ->
        let cond = cond_for_float_comparison cmp |> Cond.of_float_cond in
        (match H.reg_fp_operand_3 i.arg.(0) i.arg.(1) i.arg.(1) with
        | S_regs (rn, rm, _) -> A.ins2 FCMP rn rm
        | D_regs (rn, rm, _) -> A.ins2 FCMP rn rm);
        A.ins4 CSEL res_x (H.reg_x i.arg.(2)) (H.reg_x i.arg.(3)) (O.cond cond)
      | Ioddtest ->
        A.ins2 TST (H.reg_x i.arg.(0)) (O.bitmask 1n);
        A.ins4 CSEL res_x (H.reg_x i.arg.(1)) (H.reg_x i.arg.(2)) (O.cond NE)
      | Ieventest ->
        A.ins2 TST (H.reg_x i.arg.(0)) (O.bitmask 1n);
        A.ins4 CSEL res_x (H.reg_x i.arg.(1)) (H.reg_x i.arg.(2)) (O.cond EQ))
  | Lreloadretaddr -> ()
  | Lreturn -> A.ins0 RET
  | Llabel_for_jump_target { label; is_loop_header = _ } ->
    D.define_label (label_to_asm_label ~section:Text label);
    (* The code laid out before the label may run in the other state. *)
    Option.iter (emit_cfi_for_frame env) (Env.frame_at_label env label)
  | Llabel_for_dwarf lbl ->
    let lbl = label_to_asm_label ~section:Text lbl in
    D.define_label lbl
  | Lbranch lbl -> emit_branch lbl
  | Lcondbranch (tst, lbl) -> emit_condbranch i.arg tst lbl
  | Lcondbranch3 (lbl0, lbl1, lbl2) ->
    let section = Asm_targets.Asm_section.Text in
    let ins_cond cond lbl =
      Option.iter
        (fun lbl ->
          A.ins1 (B_cond (Branch_cond.Int cond))
            (local_label (label_to_asm_label ~section lbl)))
        lbl
    in
    A.ins_cmp (H.reg_x i.arg.(0)) (O.imm 1) O.optional_none;
    ins_cond LT lbl0;
    ins_cond EQ lbl1;
    ins_cond GT lbl2
  | Lswitch jumptbl ->
    let lbltbl = L.create Text in
    A.ins2 ADR reg_x_tmp1 (label Same_section_and_unit lbltbl);
    A.ins4 ADD_shifted_register reg_x_tmp1 reg_x_tmp1
      (H.reg_x i.arg.(0))
      (O.optional_shift ~kind:Ast.Operand.Shift.Kind.LSL ~amount:2);
    A.ins1 BR reg_x_tmp1;
    D.define_label lbltbl;
    for j = 0 to Array.length jumptbl - 1 do
      let jumplbl = label_to_asm_label ~section:Text jumptbl.(j) in
      A.ins1 B (local_label jumplbl)
    done
  (*= Alternative:
        let lbltbl = Cmm.new_label() in
        emit_printf "	adr	%a, %a\n" femit_reg reg_tmp1 femit_label lbltbl;
        emit_printf "	ldr	%a, [%a, %a, lsl #2]\n" femit_wreg reg_tmp2
          femit_reg reg_tmp1 femit_reg i.arg.(0);
        emit_printf "	add	%a, %a, sxtb\n" femit_reg reg_tmp1 femit_wreg
          reg_tmp2;
        emit_printf "	br	%a\n" femit_reg reg_tmp1;
        emit_printf "%a:\n" femit_label lbltbl;
        for j = 0 to Array.length jumptbl - 1 do
            emit_printf "	.4byte	%a - %a\n" femit_label jumptbl.(j)
              femit_label lbltbl
        done *)
  | Lentertrap -> ()
  | Ladjust_stack_offset { delta_bytes } ->
    D.cfi_adjust_cfa_offset ~bytes:delta_bytes;
    Env.set_stack_offset env (Env.stack_offset env + delta_bytes)
  | Lpushtrap { lbl_handler } ->
    let lbl_handler = label_to_asm_label ~section:Text lbl_handler in
    A.ins2 ADR reg_x_tmp1 (label Same_section_and_unit lbl_handler);
    Env.set_stack_offset env (Env.stack_offset env + 16);
    A.ins3 (STP X) reg_x_trap_ptr reg_x_tmp1
      (O.mem_pre_pair ~base:R.sp ~offset:(-16));
    D.cfi_adjust_cfa_offset ~bytes:16;
    A.ins_mov_from_sp ~dst:reg_x_trap_ptr
  | Lpoptrap _ ->
    A.ins2 LDR reg_x_trap_ptr (O.mem_post ~base:R.sp ~offset:16);
    D.cfi_adjust_cfa_offset ~bytes:(-16);
    Env.set_stack_offset env (Env.stack_offset env - 16)
  | Lraise k -> (
    match k with
    | Raise_regular ->
      A.ins1 BL (runtime_function S.Predef.caml_raise_exn);
      record_frame env Reg.Set.empty (Dbg_raise i.dbg)
    | Raise_reraise ->
      A.ins1 BL (runtime_function S.Predef.caml_reraise_exn);
      record_frame env Reg.Set.empty (Dbg_raise i.dbg)
    | Raise_notrace ->
      A.ins_mov_to_sp ~src:reg_x_trap_ptr;
      A.ins3 (LDP X) reg_x_trap_ptr reg_x_tmp1
        (O.mem_post_pair ~base:R.sp ~offset:16);
      A.ins1 BR reg_x_tmp1)
  | Lstackcheck { max_frame_size_bytes } ->
    assembly_code_for_stack_check env ~far:false ~max_frame_size_bytes
  | Lop (Specific (Ifar_stackcheck { max_frame_size_bytes })) ->
    assembly_code_for_stack_check env ~far:true ~max_frame_size_bytes
  | Lop (Specific (Illvm_intrinsic intr)) ->
    Misc.fatal_errorf
      "Emit: Unexpected llvm_intrinsic %s: not using LLVM backend" intr
  | Lop Trace_pc_guard_gate -> Emit_sancov.emit_gate ~res:i.res.(0)
  | Lop (Trace_pc_guard index) ->
    Emit_sancov.emit_call !sancov ~live:i.live ~move:(move env) ~index

let emit_instr env i =
  try emit_instr env i
  with exn ->
    Format.eprintf "Exception whilst emitting instruction:@ %a\n"
      Printlinear.instr i;
    raise exn

(* Branch relaxation, including instruction size computation pass *)

let with_measuring ~f =
  Emitaux.with_snapshot ~f:(fun () ->
      D.with_measuring ~f:(fun () -> A.with_measuring ~f))

let measure_emit_instr env i = with_measuring ~f:(fun () -> emit_instr env i)

let compute_instruction_sizes env code =
  let sizes_rev = ref [] in
  let rec walk instr =
    match instr.Linear.desc with
    | Lend -> ()
    | Lprologue | Lepilogue_open | Lepilogue_close | Lreloadretaddr | Lreturn
    | Lentertrap | Lpoptrap _ | Lop _ | Lcall_op _ | Llabel_for_jump_target _
    | Llabel_for_dwarf _ | Lbranch _ | Lcondbranch _ | Lcondbranch3 _
    | Lswitch _ | Ladjust_stack_offset _ | Lpushtrap _ | Lraise _
    | Lstackcheck _ ->
      let m = measure_emit_instr env instr in
      let size : Branch_relaxation_intf.instruction_size =
        { size = m.count; max_displacement = m.min_max_displacement }
      in
      sizes_rev := size :: !sizes_rev;
      walk instr.next
  in
  walk code;
  List.rev !sizes_rev

let measure_instruction_count f = (with_measuring ~f).count

let out_of_line_code_block_sizes env =
  List.map
    (fun gc -> measure_instruction_count (fun () -> emit_call_gc gc))
    (Env.call_gc_sites env)
  @ List.map
      (fun lr -> measure_instruction_count (fun () -> emit_local_realloc lr))
      (Env.local_realloc_sites env)
  @
  match Env.stack_realloc env with
  | None -> []
  | Some _ -> [measure_instruction_count (fun () -> emit_stack_realloc env)]

type relaxed_instruction =
  | Far_poll
  | Far_alloc of
      { num_bytes : int;
        dbginfo : Cmm.alloc_dbginfo;
        res : Reg.t;
        mode : Cmm.Alloc_mode.t
      }
  | Far_stackcheck of { max_frame_size_bytes : int }
  | Condbranch of
      { test : Operation.test;
        lbl : Cmm.label;
        arg : Reg.t array
      }
  | Branch of Cmm.label

let emit_relaxed_instruction (relaxed : relaxed_instruction) =
  match relaxed with
  | Far_poll ->
    let _gc_lbl, _gc_return_lbl =
      assembly_code_for_poll0 ~far:true ~return_label:None
    in
    ()
  | Far_alloc { num_bytes; res; dbginfo = _; mode = Heap } ->
    let _gc_lbl, _gc_return_lbl =
      assembly_code_for_fast_heap_allocation0 ~n:num_bytes ~far:true
        ~res_reg:(H.reg_x res)
    in
    ()
  | Far_alloc { num_bytes; res; dbginfo = _; mode = Local } ->
    let _lr_lbl, _lr_return_lbl =
      assembly_code_for_local_allocation0 ~n:num_bytes ~far:true
        ~res_reg:(H.reg_x res)
    in
    ()
  | Far_stackcheck { max_frame_size_bytes } ->
    if Config.no_stack_checks
    then emit_stack_probes ~max_frame_size_bytes
    else
      let _sc_label, _sc_return =
        assembly_code_for_stack_check0 ~far:true ~max_frame_size_bytes
      in
      ()
  | Condbranch { test; lbl; arg } -> emit_condbranch arg test lbl
  | Branch lbl -> emit_branch lbl

let measure_relaxed_instruction ri =
  let m = with_measuring ~f:(fun () -> emit_relaxed_instruction ri) in
  { Branch_relaxation_intf.size = m.count;
    max_displacement = m.min_max_displacement
  }

let relax_branches env body =
  let initial_sizes, out_of_line_code_block_sizes, num_call_gc_sites =
    (* Take a copy of [sizing_env] so we don't disturb the caller's [env] *)
    let sizing_env = Env.copy env in
    let initial_sizes = compute_instruction_sizes sizing_env body in
    let out_of_line_code_block_sizes =
      out_of_line_code_block_sizes sizing_env
    in
    let num_call_gc_sites = List.length (Env.call_gc_sites sizing_env) in
    initial_sizes, out_of_line_code_block_sizes, num_call_gc_sites
  in
  let module BR = Branch_relaxation.Make (struct
    type distance = int

    type nonrec relaxed_instruction = relaxed_instruction

    let offset_pc_at_branch = 0

    let relaxed_instruction_size ri = measure_relaxed_instruction ri

    let relaxed_instruction_desc ri : Linear.instruction_desc =
      match ri with
      | Far_poll -> Lop (Specific Ifar_poll)
      | Far_alloc { num_bytes; dbginfo; res = _; mode } ->
        Lop (Specific (Ifar_alloc { bytes = num_bytes; dbginfo; mode }))
      | Far_stackcheck { max_frame_size_bytes } ->
        Lop (Specific (Ifar_stackcheck { max_frame_size_bytes }))
      | Condbranch { test; lbl; arg = _ } -> Lcondbranch (test, lbl)
      | Branch lbl -> Lbranch lbl

    let relax_poll () = Far_poll

    let relax_allocation ~num_bytes ~dbginfo ~res ~mode =
      Far_alloc { num_bytes; dbginfo; res; mode }

    let relax_stackcheck ~max_frame_size_bytes =
      Far_stackcheck { max_frame_size_bytes }

    let relax_condbranch test lbl ~arg = Condbranch { test; lbl; arg }

    let relax_branch lbl = Branch lbl
  end) in
  BR.relax body ~initial_sizes ~out_of_line_code_block_sizes;
  num_call_gc_sites

(* Emission of an instruction sequence *)

let rec emit_all env i =
  (* CR-soon xclerc for xclerc: get rid of polymorphic compare. *)
  if Stdlib.compare i.desc Lend = 0
  then ()
  else (
    emit_instr env i;
    emit_all env i.next)

(* Whether [op] is a stack check that branch relaxation has rewritten. *)
let[@warning "-fragile-match"] is_far_stack_check : Operation.t -> bool =
  function
  | Specific (Ifar_stackcheck _) -> true
  | _ -> false

(* Whether [i] or an instruction after it is a stack check. *)
let[@warning "-fragile-match"] rec has_stack_check (i : Linear.instruction) =
  match i.desc with
  | Lend -> false
  | Lstackcheck _ -> true
  | Lop op when is_far_stack_check op -> true
  | _ -> has_stack_check i.next

(* Whether the prologue is in the first block of the function. Every other block
   then runs with the frame of the function. *)
let rec prologue_in_entry_block (i : Linear.instruction) =
  match i.desc with
  | Lprologue -> true
  | Lop _ | Lreloadretaddr | Llabel_for_dwarf _ | Ladjust_stack_offset _
  | Lstackcheck _ ->
    prologue_in_entry_block i.next
  | Lend | Lepilogue_open | Lepilogue_close | Lcall_op _ | Lreturn
  | Llabel_for_jump_target _ | Lbranch _ | Lcondbranch _ | Lcondbranch3 _
  | Lswitch _ | Lentertrap | Lpushtrap _ | Lpoptrap _ | Lraise _ ->
    false

(* With shrink-wrapped prologues, a block can be laid out after code that runs
   with the frame of the function while the block runs without it, or the
   reverse. The CFI directives describe the code in the order it is laid out, so
   the rules are set again at the labels where the two differ. This computes,
   for each label, whether the frame is allocated when control reaches it, by
   taking the instructions in the order in which they run.

   A label that follows a call takes its state from the branches that lead to
   it, if there are any, since the call might never return. All code that runs
   without the frame is reachable without passing a call, so it has its state
   before labels after calls are considered. A block that needs no frame and is
   reached in both states keeps the state in which the scan reaches it first. *)
let compute_frame_at_labels (fundecl : Linear.fundecl) =
  let frame_at_labels = Label.Tbl.create 16 in
  let code_at = Label.Tbl.create 16 in
  let rec index (i : Linear.instruction) =
    match i.desc with
    | Lend -> ()
    | Llabel_for_jump_target { label; is_loop_header = _ } ->
      Label.Tbl.replace code_at label i.next;
      index i.next
    | Lprologue | Lepilogue_open | Lepilogue_close | Lop _ | Lcall_op _
    | Lreloadretaddr | Lreturn | Llabel_for_dwarf _ | Lbranch _ | Lcondbranch _
    | Lcondbranch3 _ | Lswitch _ | Lentertrap | Ladjust_stack_offset _
    | Lpushtrap _ | Lpoptrap _ | Lraise _ | Lstackcheck _ ->
      index i.next
  in
  index fundecl.fun_body;
  let branches = Stack.create () in
  let after_calls = Queue.create () in
  let branch frame label =
    if not (Label.Tbl.mem frame_at_labels label)
    then (
      Label.Tbl.replace frame_at_labels label frame;
      Stack.push label branches)
  in
  let rec scan ~after_call frame (i : Linear.instruction) =
    match i.desc with
    | Lend -> ()
    | Llabel_for_jump_target { label; is_loop_header = _ } ->
      if after_call
      then Queue.push (label, frame) after_calls
      else if not (Label.Tbl.mem frame_at_labels label)
      then (
        Label.Tbl.replace frame_at_labels label frame;
        scan ~after_call:false frame i.next)
    | Lprologue -> scan ~after_call:false true i.next
    | Lepilogue_open -> scan ~after_call:false false i.next
    | Lbranch label -> branch frame label
    | Lcondbranch (_, label) ->
      branch frame label;
      scan ~after_call:false frame i.next
    | Lcondbranch3 (label0, label1, label2) -> (
      Option.iter (branch frame) label0;
      Option.iter (branch frame) label1;
      Option.iter (branch frame) label2;
      match label0, label1, label2 with
      | Some _, Some _, Some _ -> ()
      | None, _, _ | _, None, _ | _, _, None ->
        scan ~after_call:false frame i.next)
    | Lswitch labels -> Array.iter (branch frame) labels
    | Lpushtrap { lbl_handler } ->
      branch frame lbl_handler;
      scan ~after_call:false frame i.next
    | Lcall_op (Ltailcall_imm { func }) ->
      if String.equal func.sym_name fundecl.fun_name
      then Option.iter (branch frame) fundecl.fun_tailrec_entry_point_label
    | Lcall_op (Ltailcall_ind | Lextcall { returns = false; _ })
    | Lreturn | Lraise _ | Lepilogue_close ->
      ()
    | Lcall_op (Lcall_ind | Lcall_imm _ | Lextcall { returns = true; _ }) ->
      scan ~after_call:true frame i.next
    | Ladjust_stack_offset _ | Llabel_for_dwarf _ ->
      scan ~after_call frame i.next
    | Lop _
    | Lcall_op (Lprobe _)
    | Lreloadretaddr | Lentertrap | Lpoptrap _ | Lstackcheck _ ->
      scan ~after_call:false frame i.next
  in
  let scan_from label =
    scan ~after_call:false
      (Label.Tbl.find frame_at_labels label)
      (Label.Tbl.find code_at label)
  in
  scan ~after_call:false false fundecl.fun_body;
  let rec drain () =
    match Stack.pop_opt branches with
    | Some label ->
      scan_from label;
      drain ()
    | None -> (
      match Queue.take_opt after_calls with
      | Some (label, frame) ->
        if not (Label.Tbl.mem frame_at_labels label)
        then (
          Label.Tbl.replace frame_at_labels label frame;
          scan_from label);
        drain ()
      | None -> ())
  in
  drain ();
  frame_at_labels

(* Counters on the machine instructions of a function *)

let emitted_instruction_kind
    (Ast.Instruction.I { name; operands = _ } : Ast.Instruction.t) :
    Emitted_counters.instruction_kind =
  match name with
  | B_cond _ | CBZ | CBNZ | TBZ | TBNZ -> Cond_jump
  | B -> Jump
  | BR -> Indirect_jump
  | BL -> Call
  | BLR -> Indirect_call
  | CSEL | FCSEL -> Cmov
  | ABS_vector | ADDP_vector | ADDS | ADDV | ADD_immediate
  | ADD_shifted_register | ADD_vector | ADR | ADRP | AND_immediate
  | AND_shifted_register | AND_vector | ASRV | CLZ | CM_register _ | CM_zero _
  | CNT | CNT_vector | CSINC | CTZ | DMB _ | DSB _ | DUP _ | EOR_immediate
  | EOR_shifted_register | EOR_vector | EXT | FABS | FADD | FADDP_vector
  | FADD_vector | FCMP | FCM_register _ | FCM_zero _ | FCVT | FCVTL_vector
  | FCVTNS | FCVTNS_vector | FCVTN_vector | FCVTZS | FCVTZS_vector | FDIV
  | FDIV_vector | FMADD | FMAX | FMAX_vector | FMIN | FMIN_vector | FMOV_fp
  | FMOV_gp_to_fp_32 | FMOV_gp_to_fp_64 | FMOV_fp_to_gp_32 | FMOV_fp_to_gp_64
  | FMOV_scalar_immediate | FMSUB | FMUL | FMUL_vector | FNEG | FNEG_vector
  | FNMADD | FNMSUB | FNMUL | FRECPE_vector | FRINT _ | FRINT_vector _
  | FRSQRTE_vector | FSQRT | FSQRT_vector | FSUB | FSUB_vector | INS _ | INS_V _
  | LDAR | LDP _ | LDR | LDRB | LDRH | LDRSB | LDRSH | LDRSW | LDR_simd_and_fp
  | LSLV | LSRV | MADD | MOVI | MOVK | MOVN | MOVZ | MSUB | MUL_vector
  | MVN_vector | NEG_vector | NOP | ORN_shifted_register | ORR_immediate
  | ORR_shifted_register | ORR_vector | RBIT | RET | REV | REV16 | SBFM | SCVTF
  | SCVTF_vector | SDIV | UDIV | SHL | SMAX_vector | SMIN_vector | SMOV _
  | SMULH | SMULL2_vector _ | SMULL_vector _ | SQADD_vector | SQSUB_vector
  | SQXTN _ | SQXTN2 _ | SSHL_vector | SSHR | STP _ | STR | STRB | STRH
  | STR_simd_and_fp | SUBS_immediate | SUBS_shifted_register | SUB_immediate
  | SUB_shifted_register | SUB_vector | SXTL _ | TST | UADDLP_vector | UBFM
  | UMAX_vector | UMIN_vector | UMOV _ | UMULH | UMULL2_vector _
  | UMULL_vector _ | UQADD_vector | UQSUB_vector | UQXTN _ | UQXTN2 _
  | USHL_vector | USHR | UXTL _ | XTN _ | XTN2 _ | YIELD | ZIP1 | ZIP2 ->
    Other

(* Emission of a function declaration *)

let fundecl fundecl =
  Emit_sancov.start_function !sancov;
  let fun_end_label, fundecl =
    match Emitaux.Dwarf_helpers.record_dwarf_for_fundecl fundecl with
    | None -> None, fundecl
    | Some { fun_end_label; fundecl } -> Some fun_end_label, fundecl
  in
  (* Only CFI directives depend on [stack_check]. They depend on
     [frame_at_labels] too, and so does the [nop] of
     [keep_cfi_of_return_address]. *)
  let stack_check =
    Config.asm_cfi_supported
    && (not Config.no_stack_checks)
    && has_stack_check fundecl.fun_body
  in
  let frame_at_labels =
    if
      Config.asm_cfi_supported && fundecl.fun_prologue_required
      && not (prologue_in_entry_block fundecl.fun_body)
    then compute_frame_at_labels fundecl
    else Label.Tbl.create 0
  in
  let env =
    Env.create ~fastcode_flag:fundecl.fun_fast
      ~num_stack_slots:fundecl.fun_num_stack_slots
      ~prologue_required:fundecl.fun_prologue_required
      ~contains_calls:fundecl.fun_contains_calls ~function_name:fundecl.fun_name
      ~tailrec_entry_point:
        (Option.map
           (label_to_asm_label ~section:Text)
           fundecl.fun_tailrec_entry_point_label)
      ~frame_at_labels
  in
  emit_named_text_section (Env.function_name env);
  let fun_sym = S.create_global fundecl.fun_name in
  D.align ~fill:Nop ~bytes:8;
  global_maybe_protected fun_sym;
  D.type_symbol ~ty:Function fun_sym;
  (* Define both a symbol and a label so the function can be referenced either
     way. Local references use the label form to avoid ELF visibility issues. *)
  D.define_joint_label_and_symbol ~section:Text fun_sym;
  let fun_start_label = L.create_label_for_local_symbol Text fun_sym in
  emit_debug_info fundecl.fun_dbg;
  D.cfi_startproc ();
  (* [emit_stack_realloc] starts again from this state. *)
  if stack_check then D.cfi_remember_state ();
  let num_call_gc_sites = relax_branches env fundecl.fun_body in
  Emitted_counters.record (fun emitted_counters ->
      let emit () =
        emit_all env fundecl.fun_body;
        (* The out-of-line code: GC calls, local and stack reallocations. *)
        Option.iter Emitted_counters.start_out_of_line emitted_counters;
        (* The out-of-line code of allocations and polls runs with the frame. *)
        if
          Env.prologue_required env
          && not
               (List.is_empty (Env.call_gc_sites env)
               && List.is_empty (Env.local_realloc_sites env))
        then emit_cfi_for_frame env true;
        List.iter emit_call_gc (Env.call_gc_sites env);
        List.iter emit_local_realloc (Env.local_realloc_sites env);
        emit_stack_realloc env
      in
      match emitted_counters with
      | None -> emit ()
      | Some emitted_counters ->
        A.with_observe_instruction ~f:emit ~observe_instruction:(fun instr ->
            Emitted_counters.count emitted_counters
              (emitted_instruction_kind instr)));
  let num_call_gc_sites_after_relaxation =
    List.length (Env.call_gc_sites env)
  in
  if num_call_gc_sites_after_relaxation <> num_call_gc_sites
  then
    Misc.fatal_errorf
      "Branch relaxation changed the number of calls to the GC in function %s: \
       there were %d before relaxation but %d afterwards"
      (Env.function_name env) num_call_gc_sites
      num_call_gc_sites_after_relaxation;
  (match fun_end_label with
  | None -> ()
  | Some fun_end_label ->
    let fun_end_label = label_to_asm_label ~section:Text fun_end_label in
    D.define_label fun_end_label;
    Emitaux.Dwarf_helpers.record_function_range ~function_symbol:fun_sym
      ~start_label:fun_start_label ~end_label:fun_end_label
      ~offset_past_end_label:None);
  D.cfi_endproc ();
  (* The type symbol and the size are system specific. They are not output on
     macOS. The asm directives take care of correctly handling this distinction.
     For the size, they automatically emit the size [. - symbol], meaning "this
     minus symbol definition". *)
  D.type_symbol ~ty:Function fun_sym;
  D.size fun_sym;
  emit_literals env

(* Emission of data *)

let emit_data_item_actions : Emitaux.emit_data_item_actions =
  { global_maybe_protected;
    symbol_defined = (fun _ -> ());
    symbol_used = (fun _ -> ())
  }

let data l =
  D.data ();
  D.align ~fill:Zero ~bytes:8;
  List.iter (Emitaux.emit_data_item emit_data_item_actions) l

let file_emitter ~file_num ~file_name =
  D.file ~file_num:(Some file_num) ~file_name

(* Beginning / end of an assembly file *)

let begin_assembly _unix =
  reset_debug_info ();
  Probe_emission.reset ();
  sancov := Emit_sancov.create ();
  A.set_emit_string ~emit_string:Emitaux.emit_string;
  Asm_targets.Asm_label.initialize
    ~new_label:(fun () -> Cmm.new_label () |> Label.to_int)
    ~new_dwarf_label:(fun () -> Label.new_dwarf_label () |> Label.to_int);
  (* Set up binary emitter if JIT hook is registered or save_binary_sections is
     set *)
  let binary_emitter_callback = Binary_emitter_helpers.begin_emission () in
  let asm_line_buffer = Buffer.create 200 in
  D.initialize ~big_endian:Arch.big_endian
    ~emit_assembly_comments:!Oxcaml_flags.dasm_comments ~emit:(fun d ->
      (* Emit to binary emitter if enabled *)
      binary_emitter_callback d;
      (* Emit to text *)
      Buffer.clear asm_line_buffer;
      D.Directive.print asm_line_buffer d;
      Buffer.add_string asm_line_buffer "\n";
      Emitaux.emit_buffer asm_line_buffer);
  D.file ~file_num:None ~file_name:"";
  (* PR#7037 *)
  let data_begin = Cmm_helpers.make_symbol "data_begin" in
  let data_begin_sym = S.create_global data_begin in
  D.data ();
  global_maybe_protected data_begin_sym;
  D.define_symbol_label ~section:Data data_begin_sym;
  let code_begin = Cmm_helpers.make_symbol "code_begin" in
  let code_begin_sym = S.create_global code_begin in
  emit_named_text_section code_begin;
  global_maybe_protected code_begin_sym;
  D.define_symbol_label ~section:Text code_begin_sym;
  (* we need to pad here to avoid collision for the unwind test between the
     code_begin symbol and the first function. (See also #4690) Alignment is
     needed to avoid linker warnings for shared_startup__code_{begin,end} (e.g.
     tests/lib-dynlink-pr4839). *)
  if macosx
  then (
    A.ins0 NOP;
    D.align ~fill:Nop ~bytes:8);
  let code_end = Cmm_helpers.make_symbol "code_end" in
  Emitaux.Dwarf_helpers.begin_dwarf ~code_begin ~code_end ~file_emitter

(* Not implemented for arm64 *)
let register_expect_asm_callback (_ : string -> unit) = ()

let expect_asm_whole_function = ref false

let end_assembly () =
  Emit_sancov.emit_data !sancov;
  let code_end = Cmm_helpers.make_symbol "code_end" in
  let code_end_sym = S.create_global code_end in
  emit_named_text_section code_end;
  global_maybe_protected code_end_sym;
  D.define_symbol_label ~section:Text code_end_sym;
  let data_end = Cmm_helpers.make_symbol "data_end" in
  let data_end_sym = S.create_global data_end in
  D.data ();
  D.int64 0L;
  (* PR#6329 *)
  global_maybe_protected data_end_sym;
  D.define_symbol_label ~section:Data data_end_sym;
  D.int64 0L;
  D.switch_to_section Read_only_data;
  D.align ~fill:Zero ~bytes:8;
  (* #7887 *)
  let frametable = Cmm_helpers.make_symbol "frametable" in
  let frametable_sym = S.create_global frametable in
  global_maybe_protected frametable_sym;
  D.define_symbol_label ~section:Read_only_data frametable_sym;
  Emitaux.disable_short_descriptors := false;
  (* The binary emitter keeps the strings inline in the frametable section:
     same-section label differences need no relocations. *)
  let debug_strings_section : Asm_targets.Asm_section.t =
    if Binary_emitter_helpers.should_use_binary_emitter ()
    then Read_only_data
    else Debuginfo_strings
  in
  (* CR sspies: Share the [emit_frames] code with the x86 backend. *)
  emit_frames ~debug_strings_section
    { efa_code_label =
        (fun lbl ->
          let lbl = label_to_asm_label ~section:Text lbl in
          D.type_label ~ty:Function lbl;
          D.label lbl);
      efa_data_label =
        (fun lbl ->
          let lbl = label_to_asm_label ~section:Data lbl in
          D.type_label ~ty:Object lbl;
          D.label lbl);
      efa_i8 = (fun n -> D.int8 n);
      efa_i16 = (fun n -> D.int16 n);
      efa_i32 = (fun n -> D.int32 n);
      efa_u8 = (fun n -> D.uint8 n);
      efa_u16 = (fun n -> D.uint16 n);
      efa_u32 = (fun n -> D.uint32 n);
      efa_word = (fun n -> D.targetint (Targetint.of_int_exn n));
      efa_align = (fun n -> D.align ~fill:Zero ~bytes:n);
      efa_label_rel =
        (fun lbl ofs ->
          let lbl = label_to_asm_label ~section:Read_only_data lbl in
          D.between_this_and_label_offset_32bit_expr ~upper:lbl
            ~offset_upper:(Targetint.of_int32 ofs));
      efa_label_delta =
        (fun upper lower ->
          (* The return-address labels live in the text section. *)
          let upper = label_to_asm_label ~section:Text upper in
          let lower = label_to_asm_label ~section:Text lower in
          D.delta_uleb128 ~upper ~lower);
      efa_def_label =
        (fun lbl ->
          let lbl = label_to_asm_label ~section:Read_only_data lbl in
          D.define_label lbl)
    };
  D.type_symbol ~ty:Object frametable_sym;
  D.size frametable_sym;
  if not !Oxcaml_flags.internal_assembler
  then Emitaux.Dwarf_helpers.emit_dwarf ();
  Probe_emission.emit_probe_notes ~add_def_symbol:(fun _ -> ());
  D.mark_stack_non_executable ();
  (* Finalize binary emitter if enabled *)
  Binary_emitter_helpers.end_emission ()
