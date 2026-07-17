(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Gallium, INRIA Rocquencourt           *)
(*                 Benedikt Meurer, University of Siegen                  *)
(*                                                                        *)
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
(* Specific operations for the ARM processor, 64-bit mode *)

open! Int_replace_polymorphic_compare

open Format

let macosx = String.equal Config.system "macosx"

let is_asan_enabled = ref false

module Extension = struct
  type t =
    | CSSC
    | LRCPC2
    | LSE

  let all = [CSSC; LRCPC2; LSE]

  let name = function
    | CSSC -> "CSSC"
    | LRCPC2 -> "LRCPC2"
    | LSE -> "LSE"

  let description = function
    | CSSC -> "Common Short Sequence Compression"
    | LRCPC2 -> "Load-Acquire RCpc, version 2"
    | LSE -> "Large System Extensions"

  module Assembler_directive = struct
    type t =
      | Arch of string
      | Arch_extension of string
  end

  (* Only GNU as 2.42 and later accept [.arch_extension rcpc2], and LLVM has no
     name for LRCPC2, but both accept armv8.4-a, which includes it. *)
  let assembler_directive : t -> Assembler_directive.t = function
    | CSSC -> Arch_extension "cssc"
    | LRCPC2 -> Arch "armv8.4-a"
    | LSE -> Arch_extension "lse"

  let cssc = ref Config.has_cssc

  let lrcpc2 = ref Config.has_lrcpc2

  let lse = ref Config.has_lse

  let flag = function
    | CSSC -> cssc
    | LRCPC2 -> lrcpc2
    | LSE -> lse

  let enabled t = !(flag t)

  let enabled_extensions () = List.filter enabled all

  let command_line_options =
    let option t =
      let flag_name = String.lowercase_ascii (name t) in
      let default b = if b then " (default)" else "" in
      [ "-f" ^ flag_name,
        Arg.Set (flag t),
        Printf.sprintf " Enable %s (%s) instructions%s"
          (name t) (description t) (default (enabled t));
        "-fno-" ^ flag_name,
        Arg.Clear (flag t),
        Printf.sprintf " Disable %s (%s) instructions%s"
          (name t) (description t) (default (not (enabled t))) ]
    in
    List.concat_map option all
end

(* Store-ordering strategy for the multicore memory-model barrier that
   precedes a non-initializing store to a mutable field or array element.

   By default this is a store-release [stlr], which gives the required
   load->store ordering in a single instruction; with LRCPC2 it becomes
   [stlur] (a store-release with an unscaled immediate offset, avoiding an
   address computation).  A few old cores (e.g. Cortex-A53, Cortex-A72) are
   slower with a release store and instead use a [dmb ishld; str] barrier.

   [configure] selects the barrier by default by setting [Config.model] to
   "arm64_barrier".  The default can be overridden on the command line. *)
let store_release = ref (String.compare Config.model "arm64_barrier" <> 0)

(* Emit elf notes with trap handling information. *)
let trap_notes = ref true

(* Machine-specific command-line options *)

let command_line_options = [
  "-fno-asan",
    Arg.Clear is_asan_enabled,
    " Disable AddressSanitizer. This is only meaningful if the compiler was \
     built with AddressSanitizer support enabled."
  ;

  "-fbarrier-store",
    Arg.Clear store_release,
    " Use a dmb ishld; str barrier instead of a store-release for \
     assignment stores (faster on some old cores)."
  ;

  "-fstore-release",
    Arg.Set store_release,
    " Use a store-release (stlr/stlur) for assignment stores (default)."
] @ Extension.command_line_options

(* Addressing modes *)

type addressing_mode =
  | Iindexed of Arm64_ast.Ast.DSL.Validated_mem_offset.t  (* reg + displ *)
  | Ibased of Asm_targets.Asm_symbol.t * int              (* symbol + displ *)

(* We do not support the reg + shifted reg addressing mode, because
   what we really need is reg + shifted reg + displ,
   and this is decomposed in two instructions (reg + shifted reg -> tmp,
   then addressing tmp + displ). *)

(* Specific operations *)

type cmm_label = Label.t
  (* Do not introduce a dependency to Cmm *)

type bswap_bitwidth = Sixteen | Thirtytwo | Sixtyfour

(* Specific operations, including [Simd], must not raise. *)
type specific_operation =
  | Ifar_poll
  | Ifar_alloc of
      { bytes : int;
        dbginfo : Cmm.alloc_dbginfo;
        mode : Cmm.Alloc_mode.t
      }
  | Ifar_stackcheck of { max_frame_size_bytes : int }
      (* stack check whose branch to the out-of-line reallocation block has been
         relaxed to reach further (see [Branch_relaxation]) *)
  | Ishiftarith of arith_operation * int
  | Imuladd       (* multiply and add *)
  | Imulsub       (* multiply and subtract *)
  | Inegmulf      (* floating-point negate and multiply *)
  | Imuladdf      (* floating-point multiply and add *)
  | Inegmuladdf   (* floating-point negate, multiply and add *)
  | Imulsubf      (* floating-point multiply and subtract *)
  | Inegmulsubf   (* floating-point negate, multiply and subtract *)
  | Isqrtf        (* floating-point square root *)
  | Ibswap of { bitwidth: bswap_bitwidth; } (* endianness conversion *)
  | Imove8        (* 8-bit integer move *)
  | Imove16       (* 16-bit integer move *)
  | Imove32       (* 32-bit integer move *)
  | Isignext of int (* sign extension *)
  | Isimd of Simd.operation
  | Illvm_intrinsic of string

and arith_operation =
    Ishiftadd
  | Ishiftsub

(* Sizes, endianness *)

let big_endian = false

let size_addr = 8
let size_int = 8
let size_float = 8

let size_vec128 = 16
let size_vec256 = 32
let size_vec512 = 64

(* The eight registers that the short frame-descriptor format can record in
   its hot-register bitmap, numbered as in [compute_live_offset]: 0-7 are
   x0-x7. An initial guess pending measurement; a suboptimal choice only
   costs escaped descriptors. Must agree exactly with [caml_frame_hot_regs]
   in runtime/caml/frame_descriptors.h: a mismatch makes the GC scan the
   wrong registers (silent heap corruption). *)
let frame_hot_regs = [| 0; 1; 2; 3; 4; 5; 6; 7 |]

let allow_unaligned_access = true

(* Whether Ocaml provides shift operations where the shift amount is interpreted
   modulo bitwidth. *)

let ocaml_shifts_are_wrapping = true

(* Behavior of division *)

let division_crashes_on_overflow = false

(* Operations on addressing modes *)

module Validated_mem_offset = Arm64_ast.Ast.DSL.Validated_mem_offset

(* Identity addressing: offset 0, which is valid for any scale. Use scale=1. *)
let identity_addressing =
  match Validated_mem_offset.create ~scale:1 ~offset:0 with
  | Some v -> Iindexed v
  | None -> assert false (* 0 is always valid *)

let offset_addressing addr delta =
  (* Resulting offset might not be representable, but that is the
     responsibility of the caller. *)
  match addr with
  | Iindexed v ->
    let offset = Validated_mem_offset.offset v + delta in
    let scale = Validated_mem_offset.scale v in
    (match Validated_mem_offset.create ~scale ~offset with
    | Some v' -> Iindexed v'
    | None ->
      Misc.fatal_errorf
        "Arch.offset_addressing: offset %d out of range for scale %d" offset
        scale)
  | Ibased (sym, i) -> Ibased (sym, i + delta)

let num_args_addressing = function
  | Iindexed _ -> 1
  | Ibased _ -> 0

let strength_reduce_mul _mult = None

(* No arm64-specific operation can currently absorb a constant addition to one
   of its source registers. *)
let fold_delta_into_specific_operation _op ~arg_is_folded_reg:_ ~delta:_ = None

let addressing_displacement_for_llvmize addr =
  if not !Clflags.llvm_backend
  then
    Misc.fatal_error
      "Arch.displacement_addressing_for_llvmize: should only be called with \
        -llvm-backend"
  else
    match addr with
    | Iindexed v -> Validated_mem_offset.offset v
    | Ibased _ ->
      Misc.fatal_error
        "Arch.displacement_addressing_for_llvmize: unexpected addressing mode"

(* Printing operations and addressing modes *)

let print_addressing printreg addr ppf arg =
  match addr with
  | Iindexed v ->
    let n = Validated_mem_offset.offset v in
    printreg ppf arg.(0);
    if n <> 0 then fprintf ppf " + %i" n
  | Ibased(s, 0) ->
      fprintf ppf "\"%s\"" (Asm_targets.Asm_symbol.encode s)
  | Ibased(s, n) ->
      fprintf ppf "\"%s\" + %i" (Asm_targets.Asm_symbol.encode s) n

let int_of_bswap_bitwidth = function
  | Sixteen -> 16
  | Thirtytwo -> 32
  | Sixtyfour -> 64

let print_specific_operation printreg op ppf arg =
  match op with
  | Ifar_poll ->
    fprintf ppf "(far) poll"
  | Ifar_alloc { bytes; dbginfo = _; mode = Heap } ->
    fprintf ppf "(far) alloc %i" bytes
  | Ifar_alloc { bytes; dbginfo = _; mode = Local } ->
    fprintf ppf "(far) local alloc %i" bytes
  | Ifar_stackcheck { max_frame_size_bytes } ->
    fprintf ppf "(far) stackcheck %i" max_frame_size_bytes
  | Ishiftarith(op, shift) ->
      let op_name = function
      | Ishiftadd -> "+"
      | Ishiftsub -> "-" in
      let shift_mark =
       if shift >= 0
       then sprintf "<< %i" shift
       else sprintf ">> %i" (-shift) in
      fprintf ppf "%a %s %a %s"
       printreg arg.(0) (op_name op) printreg arg.(1) shift_mark
  | Imuladd ->
      fprintf ppf "(%a * %a) + %a"
        printreg arg.(0)
        printreg arg.(1)
        printreg arg.(2)
  | Imulsub ->
      fprintf ppf "-(%a * %a) + %a"
        printreg arg.(0)
        printreg arg.(1)
        printreg arg.(2)
  | Inegmulf ->
      fprintf ppf "-f (%a *f %a)"
        printreg arg.(0)
        printreg arg.(1)
  | Imuladdf ->
      fprintf ppf "%a +f (%a *f %a)"
        printreg arg.(0)
        printreg arg.(1)
        printreg arg.(2)
  | Inegmuladdf ->
      fprintf ppf "(-f %a) -f (%a *f %a)"
        printreg arg.(0)
        printreg arg.(1)
        printreg arg.(2)
  | Imulsubf ->
      fprintf ppf "%a -f (%a *f %a)"
        printreg arg.(0)
        printreg arg.(1)
        printreg arg.(2)
  | Inegmulsubf ->
      fprintf ppf "(-f %a) +f (%a *f %a)"
        printreg arg.(0)
        printreg arg.(1)
        printreg arg.(2)
  | Isqrtf ->
      fprintf ppf "sqrtf %a"
        printreg arg.(0)
  | Ibswap { bitwidth } ->
      let n = int_of_bswap_bitwidth bitwidth in
      fprintf ppf "bswap%i %a" n
        printreg arg.(0)
  | Imove8 ->
      fprintf ppf "move8 %a"
        printreg arg.(0)
  | Imove16 ->
      fprintf ppf "move16 %a"
        printreg arg.(0)
  | Imove32 ->
      fprintf ppf "move32 %a"
        printreg arg.(0)
  | Isignext n ->
      fprintf ppf "signext%d %a"
        n printreg arg.(0)
  | Isimd op ->
    Simd.print_operation printreg op ppf arg
  | Illvm_intrinsic name ->
      fprintf ppf "llvm_intrinsic %s" name

let specific_operation_name : specific_operation -> string = fun op ->
  match op with
  | Ifar_poll -> "far poll"
  | Ifar_alloc { bytes; dbginfo = _; mode = Heap } ->
      Printf.sprintf "far alloc of %d bytes" bytes
  | Ifar_alloc { bytes; dbginfo = _; mode = Local } ->
      Printf.sprintf "far local alloc of %d bytes" bytes
  | Ifar_stackcheck { max_frame_size_bytes } ->
      Printf.sprintf "far stackcheck of max frame size %d bytes"
        max_frame_size_bytes
  | Ishiftarith (op, shift) ->
      let op_name = function
        | Ishiftadd -> "+"
        | Ishiftsub -> "-" in
      let shift_mark =
        if shift >= 0
        then sprintf "<< %i" shift
        else sprintf ">> %i" (-shift) in
      Printf.sprintf "%s %s" (op_name op) shift_mark
  | Imuladd -> "muladd"
  | Imulsub -> "mulsub"
  | Inegmulf -> "negmulf"
  | Imuladdf -> "muladdf"
  | Inegmuladdf -> "negmuladdf"
  | Imulsubf -> "mulsubf"
  | Inegmulsubf -> "negmulsubf"
  | Isqrtf -> "sqrtf"
  | Ibswap _ -> "bswap"
  | Imove8 -> "move8"
  | Imove16 -> "move16"
  | Imove32 -> "move32"
  | Isignext _ -> "signext"
  | Isimd _ -> "simd"
  | Illvm_intrinsic _ -> "llvm_intrinsic"

let equal_addressing_mode left right =
  match left, right with
  | Iindexed left_v, Iindexed right_v ->
    Validated_mem_offset.equal left_v right_v
  | Ibased (left_sym, left_int), Ibased (right_sym, right_int) ->
    Asm_targets.Asm_symbol.equal left_sym right_sym
    && Int.equal left_int right_int
  | (Iindexed _ | Ibased _), _ -> false

let equal_arith_operation left right =
  match left, right with
  | Ishiftadd, Ishiftadd -> true
  | Ishiftsub, Ishiftsub -> true
  | (Ishiftadd | Ishiftsub), _ -> false

let equal_specific_operation left right =
  match left, right with
  | Ifar_poll, Ifar_poll -> true
  | Ifar_alloc { bytes = left_bytes; dbginfo = left_dbg; mode = left_mode },
    Ifar_alloc { bytes = right_bytes; dbginfo = right_dbg; mode = right_mode }
    ->
    Int.equal left_bytes right_bytes
    && Cmm.equal_alloc_dbginfo left_dbg right_dbg
    && Cmm.Alloc_mode.equal left_mode right_mode
  | Ifar_stackcheck { max_frame_size_bytes = left },
    Ifar_stackcheck { max_frame_size_bytes = right } ->
    Int.equal left right
  | Ishiftarith (left_arith_operation, left_int),
    Ishiftarith (right_arith_operation, right_int) ->
    equal_arith_operation left_arith_operation right_arith_operation
    && Int.equal left_int right_int
  | Imuladd, Imuladd -> true
  | Imulsub, Imulsub -> true
  | Inegmulf, Inegmulf -> true
  | Imuladdf, Imuladdf -> true
  | Inegmuladdf, Inegmuladdf -> true
  | Imulsubf, Imulsubf -> true
  | Inegmulsubf, Inegmulsubf -> true
  | Isqrtf, Isqrtf -> true
  | Ibswap { bitwidth = left }, Ibswap { bitwidth = right } ->
    Int.equal (int_of_bswap_bitwidth left) (int_of_bswap_bitwidth right)
  | Imove8, Imove8 -> true
  | Imove16, Imove16 -> true
  | Imove32, Imove32 -> true
  | Isignext left, Isignext right -> Int.equal left right
  | Isimd left, Isimd right -> Simd.equal_operation left right
  | Illvm_intrinsic left, Illvm_intrinsic right -> String.equal left right
  | (Ifar_alloc _  | Ifar_poll | Ifar_stackcheck _ | Ishiftarith _
    | Imuladd | Imulsub | Inegmulf | Imuladdf | Inegmuladdf | Imulsubf
    | Inegmulsubf | Isqrtf | Ibswap _ | Imove8 | Imove16 | Imove32
    | Isignext _ | Isimd _
    | Illvm_intrinsic _), _ -> false

let isomorphic_specific_operation op1 op2 =
  equal_specific_operation op1 op2

(* Specific operations that are pure *)

let operation_is_pure : specific_operation -> bool = function
  | Ifar_alloc _ | Ifar_poll | Ifar_stackcheck _ -> false
  | Ishiftarith _ -> true
  | Imuladd -> true
  | Imulsub -> true
  | Inegmulf -> true
  | Imuladdf -> true
  | Inegmuladdf -> true
  | Imulsubf -> true
  | Inegmulsubf -> true
  | Isqrtf -> true
  | Ibswap _ -> true
  | Imove8 -> true
  | Imove16 -> true
  | Imove32 -> true
  | Isignext _ -> true
  | Isimd op -> Simd.operation_is_pure op
  | Illvm_intrinsic intr ->
      Misc.fatal_errorf "Arch.operation_is_pure: Unexpected llvm_intrinsic %s: \
                                                  not using LLVM backend"
      intr

(* Specific operations that can raise *)

let operation_allocates = function
  | Ifar_alloc _ -> true
  | Ifar_poll
  | Ifar_stackcheck _
  | Imuladd
  | Imulsub
  | Inegmulf
  | Imuladdf
  | Inegmuladdf
  | Imulsubf
  | Inegmulsubf
  | Isqrtf
  | Imove8
  | Imove16
  | Imove32
  | Ishiftarith (_, _)
  | Isignext _
  | Ibswap _
  | Isimd _ -> false
  | Illvm_intrinsic _intr ->
      (* Used by the zero_alloc checker that runs before the Llvmize. *)
      false

let operation_dbg_in_frame_descr = function
  | Ifar_alloc _ | Ifar_poll ->
      (* As for [Alloc] and [Poll]: the frame descriptors of far allocations
         use the [dbginfo] of the operation, which is compared by
         [equal_specific_operation], and the ones of far polls carry no debug
         info. *)
      false
  | Ifar_stackcheck _
  | Imuladd
  | Imulsub
  | Inegmulf
  | Imuladdf
  | Inegmuladdf
  | Imulsubf
  | Inegmulsubf
  | Isqrtf
  | Imove8
  | Imove16
  | Imove32
  | Ishiftarith (_, _)
  | Isignext _
  | Ibswap _
  | Isimd _ -> false
  | Illvm_intrinsic _intr ->
      (* Only selected for the LLVM backend, which does not use [Emit]. *)
      false

(* See `amd64/arch.ml`. *)
let equal_addressing_mode_without_displ (addressing_mode_1: addressing_mode)
      (addressing_mode_2 : addressing_mode) =
  match addressing_mode_1, addressing_mode_2 with
  | Iindexed _, Iindexed _ -> true
  | Ibased (sym1, _), Ibased (sym2, _) -> Asm_targets.Asm_symbol.equal sym1 sym2
  | (Iindexed _ | Ibased _), _ -> false

let addressing_offset_in_bytes (_addressing_mode_1: addressing_mode)
      (_addressing_mode_2 : addressing_mode) ~arg_offset_in_bytes:_ _ _ =
  None
