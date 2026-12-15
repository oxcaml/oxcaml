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

[@@@ocaml.warning "+a-40-41-42"]

(* Processor descriptions *)

(* The register for a hardware register that holds a word of the given type. The
   type must be one that the class of the hardware register holds: for a type of
   another class, the result can be a different hardware register. The [typ] of
   the result need not be the given type: outside the LLVM backend, the register
   for a hardware integer register has type [Bits64] for every type of the class
   of integer registers. So the [typ] of the result does not give the type of an
   argument or result of a call, and does not say whether the GC must scan the
   register. *)
val phys_reg : Reg_type.t -> Regs.Phys_reg.t -> Reg.t

val precolored_regs : unit -> Reg.Set.t

(* If two registers have compatible types then we allow moves between them. Note
   that we never allow moves between different register classes or stack slot
   classes, so the following must hold: if [machtypes_are_compatible r1 r2] =
   true then [register_class r1] = [register_class r2] and [stack_class r1.typ]
   = [stack_class r2.typ]. *)
val types_are_compatible : Reg.t -> Reg.t -> bool

(* Calling conventions *)
val loc_arguments : Reg_type.t array -> Reg.t array * int

val loc_results_call : Reg_type.t array -> Reg.t array * int

val loc_parameters : Reg_type.t array -> Reg.t array

val loc_results_return : Reg_type.t array -> Reg.t array

(* Whether float/float32 arithmetic allows three operands. *)
val has_three_operand_float_ops : unit -> bool

(* For argument number [n] split across multiple registers, the target-specific
   implementation of [loc_external_arguments] must return [regs] such that
   [regs.(n).(0)] is to hold the part of the value at the lowest address.
   [regs.(n)] is empty for dummy arguments. *)
val loc_external_arguments :
  Cmm.exttype list -> Reg.t array array * int * Cmm.stack_align

val loc_external_results : Reg_type.t array -> Reg.t array

val loc_exn_bucket : Reg.t

(* The maximum number of arguments of an OCaml to OCaml function call for which
   it is guaranteed there will be no arguments passed on the stack. (Above this
   limit, tail call optimization may be disabled.) N.B. The values for this
   parameter in the backends currently assume that no unboxed floats are passed
   using the OCaml calling conventions. *)
val max_arguments_for_tailcalls : int

(* Registers destroyed by operations *)
val destroyed_at_raise : unit -> Reg.t array

val destroyed_at_reloadretaddr : Reg.t array

val destroyed_at_pushtrap : Reg.t array

val destroyed_at_basic : Cfg_intf.S.basic -> Reg.t array

val destroyed_at_terminator : Cfg_intf.S.terminator -> Reg.t array

(** Whether a C function may clobber, in whole or in part, the hardware register
    that the given register is in, according to the C calling convention. This
    is unlike the registers destroyed at an external call, which also include
    those used by the code sequence for such calls. The answer may be [true] for
    a register that C functions preserve under some calling conventions of the
    target. It is [false] for a register whose location is not a hardware
    register. *)
val may_be_destroyed_by_c_function : Reg.t -> bool

val is_destruction_point :
  more_destruction_points:bool -> Cfg_intf.S.terminator -> bool

(* Info for laying out the stack frame *)

val initial_stack_offset :
  num_stack_slots:int Stack_class.Tbl.t -> contains_calls:bool -> int

val trap_frame_size_in_bytes : int

val frame_required :
  fun_contains_calls:bool -> fun_num_stack_slots:int Stack_class.Tbl.t -> bool

val frame_size :
  stack_offset:int ->
  contains_calls:bool ->
  num_stack_slots:int Stack_class.Tbl.t ->
  int

type slot_offset = private
  | Bytes_relative_to_stack_pointer of int
  | Bytes_relative_to_domainstate_pointer of int

val slot_offset :
  Reg.stack_location ->
  stack_class:Stack_class.t ->
  stack_offset:int ->
  fun_contains_calls:bool ->
  fun_num_stack_slots:int Stack_class.Tbl.t ->
  slot_offset

(* Function prologues *)
val prologue_required :
  fun_contains_calls:bool -> fun_num_stack_slots:int Stack_class.Tbl.t -> bool

(** The DWARF register number corresponding to the stack pointer. *)
val stack_ptr_dwarf_register_number : int

(** The DWARF register number corresponding to the domainstate pointer. *)
val domainstate_ptr_dwarf_register_number : int

(* Calling the assembler *)
val assemble_file : string -> string -> int

(** Stash a thunk to be invoked the next time [assemble_file] is called, in
    place of shelling out to the system assembler. Used by the ARM64 binary
    emitter to defer JIT hook invocation until after
    [Zero_alloc_checker.record_unit_info] has run. Fails if a thunk is already
    pending. No-op on architectures without an in-process binary emitter
    (currently amd64). *)
val set_pending_jit_run : (unit -> unit) -> unit

(** Drop any pending thunk previously stashed by [set_pending_jit_run] without
    running it. Used to recover from compilations that aborted between stashing
    and the corresponding [assemble_file] call. *)
val clear_pending_jit_run : unit -> unit

(** [operation_supported op] returns true when [op] can be implemented directly
    with a hardware instruction. Used in Cmmgen when converting [@@builtin]
    external calls to primitive operations. *)
val operation_supported : Cmm.operation -> bool

(** [expression_supported exp] returns true when [exp] is a cmm expression
    supported by this architecture. *)
val expression_supported : Cmm.expression -> bool

(** The number of bytes each trap occupies on the stack. *)
val trap_size_in_bytes : unit -> int
