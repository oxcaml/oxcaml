(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 2000 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Machine-specific command-line options *)
[@@@ocaml.warning "+a-40-41-42"]

module Extension : sig
  (* LZCNT/TZCNT are interpreted as BSR/BSF on architectures prior to Haswell
     (i.e. without LZCNT/BMI), and do not cause an illegal instruction fault.
     That means code using LZCNT/TZCNT will silently produce wrong results. *)
  type t =
    | POPCNT
    | LZCNT
    | PREFETCHW
    | PREFETCHWT1
    | SSE3
    | SSSE3
    | SSE4_1
    | SSE4_2
    | CLMUL
    | BMI
    | BMI2
    | AVX
    | AVX2
    | F16C
    | FMA
    | AVX512F
    | AVX512DQ
    | AVX512CD
    | AVX512BW
    | AVX512VL
    | AES
    | AVX512_BF16
    | VPCLMULQDQ
    | AVX512_VBMI
    | AVX512_VBMI2
    | VAES
    | AVX512_BITALG
    | AVX512_VPOPCNTDQ
    | AVX512_IFMA
    | GFNI

  val name : t -> string

  val enabled : t -> bool
  val available : unit -> t list

  val enabled_vec256 : unit -> bool
  val enabled_vec512 : unit -> bool
  val enabled_instruction : Amd64_simd_instrs.instr -> bool

  (* Raised when the code being compiled requires a disabled extension. *)
  exception Disabled of string
end

val trap_notes : bool ref
val arch_check_symbols : bool ref
val is_asan_enabled : bool ref
val command_line_options : (string * Arg.spec * string) list

(* Specific operations for the AMD64 processor *)

type sym_global = Global | Local

type addressing_mode =
    Ibased of string * sym_global * int (* symbol + displ *)
  | Iindexed of int                     (* reg + displ *)
  | Iindexed2 of int                    (* reg + reg + displ *)
  | Iscaled of int * int                (* reg * scale + displ *)
  | Iindexed2scaled of int * int        (* reg + reg * scale + displ *)

val equal_addressing_mode : addressing_mode -> addressing_mode -> bool

type prefetch_temporal_locality_hint = Nonlocal | Low | Moderate | High

type prefetch_info = {
  is_write: bool;
  locality: prefetch_temporal_locality_hint;
  addr: addressing_mode;
}

type bswap_bitwidth = Sixteen | Thirtytwo | Sixtyfour

type float_width = Cmm.float_width

type specific_operation =
    Ilea of addressing_mode             (* "lea" gives scaled adds *)
  | Istore_int of nativeint * addressing_mode * bool
                                        (* Store an integer constant *)
  | Ioffset_loc of int * addressing_mode (* Add a constant to a location *)
  | Ifloatarithmem of float_width * float_operation * addressing_mode
                                       (* Float arith operation with memory *)
  | Ibswap of { bitwidth: bswap_bitwidth; } (* endianness conversion *)
  | Isextend32                         (* 32 to 64 bit conversion with sign
                                          extension *)
  | Izextend32                         (* 32 to 64 bit conversion with zero
                                          extension *)
  | Ineg                               (* integer negation *)
  | Irdtsc                             (* read timestamp *)
  | Irdpmc                             (* read performance counter *)
  | Ilfence                            (* load fence *)
  | Isfence                            (* store fence *)
  | Imfence                            (* memory fence *)
  | Ipackf32                           (* UNPCKLPS on registers; see Cpackf32 *)
  | Isimd of Simd.operation            (* SIMD instruction set operations *)
  | Isimd_mem of Simd.Mem.operation * addressing_mode
                                       (* SIMD instruction set operations
                                          with memory args *)
  | Icldemote of addressing_mode       (* hint to demote a cacheline to L3 *)
  | Iprefetch of                       (* memory prefetching hint *)
      { is_write: bool;
        locality: prefetch_temporal_locality_hint;
        addr: addressing_mode;
      }
  | Illvm_intrinsic of string

and float_operation =
  | Ifloatadd
  | Ifloatsub
  | Ifloatmul
  | Ifloatdiv

val equal_specific_operation : specific_operation -> specific_operation -> bool

val big_endian : bool

val size_addr : int

val size_int : int

val size_float : int

(** Registers encodable in the short frame descriptors' hot-register bitmap,
    numbered as in [compute_live_offset]; must agree with
    [caml_frame_hot_regs] in runtime/caml/frame_descriptors.h. *)
val frame_hot_regs : int array

val size_vec128 : int

val size_vec256 : int

val size_vec512 : int

(* Whether Ocaml provides shift operations where the shift amount is interpreted
   modulo bitwidth. *)
val ocaml_shifts_are_wrapping : bool

val allow_unaligned_access : bool

val division_crashes_on_overflow : bool

val identity_addressing : addressing_mode

val offset_addressing : addressing_mode -> int -> addressing_mode

val num_args_addressing : addressing_mode -> int

(* Strength-reduce [x * mult] into a single [lea] for [mult] in {3, 5, 9}. *)
val strength_reduce_mul : int -> specific_operation option

(** [fold_delta_into_specific_operation op ~arg_is_folded_reg ~delta] is used
    by the peephole optimizer to delete an instruction [r := r + delta] that
    immediately precedes the instruction carrying [op].
    [arg_is_folded_reg.(i)] is true iff the [i]-th argument of that
    instruction is [r]. Returns [Some op'] where [op'], reading the value [r]
    had before the deleted addition, computes the same result as [op] reading
    [r + delta]; returns [None] when [op] cannot absorb the delta. Never
    returns [Some] when [op] does not read [r] (this preserves liveness). *)
val fold_delta_into_specific_operation :
  specific_operation -> arg_is_folded_reg:bool array -> delta:int ->
  specific_operation option

val addressing_displacement_for_llvmize : addressing_mode -> int

val print_addressing :
  (Format.formatter -> 'a -> unit) -> addressing_mode ->
  Format.formatter -> 'a array -> unit

val specific_operation_name : specific_operation -> string

val print_specific_operation :
  (Format.formatter -> 'a -> unit) -> specific_operation ->
  Format.formatter -> 'a array -> unit

val win64 : bool

val operation_is_pure : specific_operation -> bool

val operation_allocates : specific_operation -> bool

(* Specific operations such that the emitter records the debug info of the
   instruction (as opposed to debug info carried by the operation itself) in
   a frame descriptor; see [Cfg_merge_blocks]. *)

val operation_dbg_in_frame_descr : specific_operation -> bool

val float_cond_and_need_swap
  :  Scalar.Float_comparison.t -> X86_ast.float_condition * bool

val isomorphic_specific_operation : specific_operation -> specific_operation -> bool
(* addressing mode functions *)

val equal_addressing_mode_without_displ : addressing_mode -> addressing_mode -> bool

val addressing_offset_in_bytes
  : addressing_mode
  -> addressing_mode
  -> arg_offset_in_bytes:('a -> 'a -> int option)
  -> 'a array
  -> 'a array
  -> int option

(* If the addressing mode is a single base register plus a constant
   displacement, return that displacement in bytes; otherwise [None]. *)
val addressing_displacement_in_bytes : addressing_mode -> int option
