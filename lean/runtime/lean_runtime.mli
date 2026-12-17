(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(** The Lean runtime, for Lean code compiled by OxCaml.

    Each function named [lean_...] implements the Lean runtime function of the
    same name (see Lean's [lean.h]), with OxCaml values in place of Lean
    objects; those named after functions of C's mathematical library implement
    those, and those named [oxcaml_...] are for the compiler. The compiler
    finds all of them by name in this interface, and calls them as the
    [@[extern]] declarations in Lean say:

    - boxed Lean values are OxCaml values;

    - [UInt8], [UInt16], [UInt32], [Bool] and [Char] are [int#], and the signed
      [Int8], [Int16] and [Int32] are held in them as their bit patterns;

    - [UInt64] and [Int64] are [int64_u], [USize] and [ISize] are
      [nativeint_u], [Float] is [float#] and [Float32] is [float32_u];

    - erased and [Void] parameters are absent; a function left with no
      parameters takes [unit].

    This interface is for code that the compiler generates, not for OxCaml
    code: Lean's type checker has checked the calls, and the types here say
    how values are represented and little about what they are. OxCaml code
    uses [Lean_types] and the interfaces that the exporter generates.

    The signature is the one that the compiler infers for the implementation
    ([ocamlopt -i]), less what is not such a function, and with every array
    written as a ['a lean_array] of what it holds. *)

type nat = Obj.t

type lean_int = Obj.t

val lean_nat_add : nat -> nat -> nat

val lean_nat_succ : nat -> nat

val lean_nat_sub : nat -> nat -> nat

val lean_nat_pred : nat -> nat

val lean_nat_mul : nat -> nat -> nat

val lean_nat_div : nat -> nat -> nat

val lean_nat_div_exact : nat -> nat -> nat

val lean_nat_mod : nat -> nat -> nat

val lean_nat_dec_eq : nat -> nat -> int#

val lean_nat_dec_lt : nat -> nat -> int#

val lean_nat_dec_le : nat -> nat -> int#

val lean_nat_land : nat -> nat -> nat

val lean_nat_lor : nat -> nat -> nat

val lean_nat_lxor : nat -> nat -> nat

val lean_nat_shiftl : nat -> nat -> nat

val lean_nat_shiftr : nat -> nat -> nat

val lean_nat_pow : nat -> nat -> nat

val lean_nat_powmod : nat -> nat -> nat -> nat

val lean_nat_gcd : nat -> nat -> nat

val lean_nat_log2 : nat -> nat

val lean_nat_trailing_zeros : nat -> nat

val lean_nat_hash : nat -> int64_u

val lean_nat_big_to_decimal : nat -> string

val oxcaml_cstr_to_nat : string -> nat

val lean_string_slice_to_nat : Obj.t -> Obj.t

val lean_system_platform_nbits : unit -> nat

val lean_obj_tag_nat : Obj.t -> nat

val lean_nat_to_int : nat -> lean_int

val lean_int_neg_succ_of_nat : nat -> lean_int

val lean_int_neg : lean_int -> lean_int

val lean_int_add : lean_int -> lean_int -> lean_int

val lean_int_sub : lean_int -> lean_int -> lean_int

val lean_int_mul : lean_int -> lean_int -> lean_int

val lean_int_div : lean_int -> lean_int -> lean_int

val lean_int_div_exact : lean_int -> lean_int -> lean_int

val lean_int_mod : lean_int -> lean_int -> lean_int

val lean_int_ediv : lean_int -> lean_int -> lean_int

val lean_int_emod : lean_int -> lean_int -> lean_int

val lean_int_dec_eq : lean_int -> lean_int -> int#

val lean_int_dec_lt : lean_int -> lean_int -> int#

val lean_int_dec_le : lean_int -> lean_int -> int#

val lean_int_dec_nonneg : lean_int -> int#

val lean_nat_abs : lean_int -> nat

val lean_int_to_nat : lean_int -> nat

val lean_int_trailing_zeros : lean_int -> nat

val lean_int_big_to_decimal : lean_int -> string

val lean_cstr_to_int : string -> lean_int

val lean_uint8_of_nat : nat -> int#

val lean_uint16_of_nat : nat -> int#

val lean_uint32_of_nat : nat -> int#

val lean_uint64_of_nat : nat -> int64_u

val lean_usize_of_nat : nat -> nativeint_u

val lean_uint8_of_nat_mk : nat -> int#

val lean_uint16_of_nat_mk : nat -> int#

val lean_uint32_of_nat_mk : nat -> int#

val lean_uint64_of_nat_mk : nat -> int64_u

val lean_usize_of_nat_mk : nat -> nativeint_u

val lean_int8_of_nat : nat -> int#

val lean_int16_of_nat : nat -> int#

val lean_int32_of_nat : nat -> int#

val lean_int64_of_nat : nat -> int64_u

val lean_isize_of_nat : nat -> nativeint_u

val lean_int8_of_int : nat -> int#

val lean_int16_of_int : nat -> int#

val lean_int32_of_int : nat -> int#

val lean_int64_of_int : nat -> int64_u

val lean_isize_of_int : nat -> nativeint_u

val lean_uint8_to_nat : int# -> nat

val lean_uint16_to_nat : int# -> nat

val lean_uint32_to_nat : int# -> nat

val lean_uint64_to_nat : int64_u -> nat

val lean_usize_to_nat : nativeint_u -> nat

val lean_int8_to_int : int# -> lean_int

val lean_int16_to_int : int# -> lean_int

val lean_int32_to_int : int# -> lean_int

val lean_int64_to_int_sint : int64_u -> lean_int

val lean_isize_to_int : nativeint_u -> lean_int

(** [nat_of_int] and [int_of_int] are for the tests of the runtime. The
    argument of [nat_of_int] must not be negative. *)
val nat_of_int : int -> nat

val int_of_int : int -> lean_int

type io_error =
  Lean_io.io_error =
  | Already_exists of string option * string * int#
  | Other_error of string * int#
  | Resource_busy of string * int#
  | Resource_vanished of string * int#
  | Unsupported_operation of string * int#
  | Hardware_fault of string * int#
  | Unsatisfied_constraints of string * int#
  | Illegal_operation of string * int#
  | Protocol_error of string * int#
  | Time_expired of string * int#
  | Interrupted of string * string * int#
  | No_file_or_directory of string * string * int#
  | Invalid_argument of string option * string * int#
  | Permission_denied of string option * string * int#
  | Resource_exhausted of string option * string * int#
  | Inappropriate_type of string option * string * int#
  | No_such_thing of string option * string * int#
  | Unexpected_eof
  | User_error of string

type 'a io = ('a, io_error) result

val lean_st_mk_ref : Obj.t -> Lean_ref.t

val lean_st_ref_get : Lean_ref.t -> Obj.t

val lean_st_ref_put : Lean_ref.t -> Obj.t -> unit

val lean_st_ref_take : Lean_ref.t -> Obj.t

val lean_st_ref_ptr_eq : Lean_ref.t -> Lean_ref.t -> int#

val lean_st_ref_swap : Lean_ref.t -> Obj.t -> Obj.t

type stream = Lean_io.stream

val lean_get_stdin : unit -> stream

val lean_get_stdout : unit -> stream

val lean_get_stderr : unit -> stream

val lean_get_set_stdin : stream -> stream

val lean_get_set_stdout : stream -> stream

val lean_get_set_stderr : stream -> stream

type handle = Lean_io.handle

val lean_io_prim_handle_mk : string -> int# -> handle io

val lean_io_prim_handle_read :
  handle -> nativeint_u -> Lean_sarray.Byte_array.t io

val lean_io_prim_handle_get_line : handle -> String.t io

val lean_io_prim_handle_write : handle -> Lean_sarray.Byte_array.t -> unit io

val lean_io_prim_handle_put_str : handle -> string -> unit io

val lean_io_prim_handle_flush : handle -> unit io

val lean_io_prim_handle_rewind : handle -> unit io

val lean_io_prim_handle_truncate : handle -> unit io

val lean_io_prim_handle_is_tty : handle -> int#

val lean_io_prim_handle_lock : handle -> int# -> unit io

val lean_io_prim_handle_try_lock : handle -> int# -> bool io

val lean_io_prim_handle_unlock : handle -> unit io

val lean_io_remove_file : string -> unit io

val lean_io_create_dir : string -> unit io

val lean_io_remove_dir : string -> unit io

val lean_io_rename : string -> string -> unit io

val lean_io_rename_if_new : string -> string -> unit io

val lean_io_hard_link : string -> string -> unit io

val lean_chmod : string -> int# -> unit io

val lean_io_current_dir : unit -> string io

val lean_io_realpath : string -> (string, io_error) result

val lean_io_app_path : unit -> (string, io_error) result

type system_time = Lean_io.system_time

type metadata = Lean_io.metadata

val lean_io_metadata : string -> metadata io

val lean_io_symlink_metadata : string -> metadata io

val lean_io_create_tempfile : unit -> (handle * string, io_error) result

val lean_io_create_tempdir : unit -> (string, io_error) result

val lean_io_getenv : string -> String.t option

val lean_io_mono_nanos_now : unit -> Lean_nat.nat

val lean_io_mono_ms_now : unit -> Lean_nat.nat

val lean_io_get_random_bytes : nativeint_u -> Lean_sarray.Byte_array.t io

val lean_dbg_sleep : int# -> (unit -> 'a) -> 'a

val lean_io_timeit : string -> (unit -> 'a io) -> 'a io

val lean_io_allocprof : string -> (unit -> 'a io) -> 'a io

val lean_io_mark_end_initialization : unit -> unit

val lean_io_initializing : unit -> int#

val lean_io_get_num_heartbeats : unit -> Lean_nat.nat

val lean_io_set_heartbeats : Lean_nat.nat -> unit

val lean_io_process_get_current_dir : unit -> string io

val lean_io_process_set_current_dir : string -> unit io

val lean_io_process_get_pid : unit -> int#

val lean_io_get_tid : unit -> int64_u

type stdio_config = Lean_io.stdio_config

type process = Lean_io.process

type child = Lean_io.child

val lean_io_process_child_wait : stdio_config -> child -> int io

val lean_io_process_child_try_wait : stdio_config -> child -> int option io

val lean_io_process_child_kill : stdio_config -> child -> int# -> unit io

val lean_io_process_child_pid : stdio_config -> child -> int#

val lean_io_process_child_take_stdin :
  ('a : any). stdio_config -> child -> (Obj.t * child, 'a) result

val lean_io_exit : int# -> 'a

val lean_io_force_exit : int# -> 'a

val lean_init_task_manager : unit -> unit

val lean_finalize_task_manager : unit -> unit

val lean_task_pure : 'a -> 'a Lean_task.t

val lean_task_spawn : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

val lean_task_get : 'a Lean_task.t -> 'a

val lean_task_get_own : 'a Lean_task.t -> 'a

val lean_task_map :
  ('a -> 'b) -> 'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_task_bind :
  'a Lean_task.t ->
  ('a -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_io_as_task : (unit -> 'a) -> Lean_nat.nat -> 'a Lean_task.t

val lean_io_map_task :
  ('a -> unit -> 'b) ->
  'a Lean_task.t -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_io_bind_task :
  'a Lean_task.t ->
  ('a -> unit -> 'b Lean_task.t) -> Lean_nat.nat -> int# -> 'b Lean_task.t

val lean_io_wait : 'a Lean_task.t -> 'a

val lean_io_wait_any : 'a Lean_task.t list -> 'a

val lean_io_cancel : 'a Lean_task.t -> unit

val lean_io_get_task_state : 'a Lean_task.t -> int#

val lean_io_promise_new : unit -> 'a Lean_task.promise

val lean_io_promise_resolve : 'a -> 'a Lean_task.promise -> unit

val lean_io_promise_result_opt :
  'a Lean_task.promise -> 'a option Lean_task.t

val lean_option_get_or_block : Obj.t option -> Obj.t

val lean_io_check_canceled : unit -> int#

val oxcaml_mark_persistent : Obj.t -> Obj.t

val oxcaml_run_init : Obj.t io -> Obj.t

(** How unboxed numbers are boxed, for the tests of the runtime. *)
external tag : int# -> int = "%tag_int"

external untag : int -> int# = "%untag_int"

external box_int64 : int64_u -> int64 = "%box_int64"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

external box_float : float# -> float = "%box_float"

external unbox_float : float -> float# = "%unbox_float"

external box_float32 : float32_u -> float32 = "%box_float32"

external unbox_float32 : float32 -> float32_u = "%unbox_float32"

(** A Lean [Array] of elements of the given type: a [Lean_array.t], which
    does not say what it holds. Every array in this interface has this type,
    so that what is read from an array has the type of what was stored
    there. *)
type 'a lean_array

val lean_panic_fn : 'a -> string -> 'a

val lean_panic_fn_borrowed : 'a -> string -> 'a

val lean_sorry : int# -> 'a

val lean_float_add : float# -> float# -> float#

val lean_float_sub : float# -> float# -> float#

val lean_float_mul : float# -> float# -> float#

val lean_float_div : float# -> float# -> float#

val lean_float_negate : float# -> float#

val lean_float_beq : float# -> float# -> int#

val lean_float_decLt : float# -> float# -> int#

val lean_float_decLe : float# -> float# -> int#

val lean_float_isnan : float# -> int#

val lean_float_isfinite : float# -> int#

val lean_float_isinf : float# -> int#

val lean_float_to_float32 : float# -> float32_u

val lean_float32_to_float : float32_u -> float#

val lean_float_to_uint8 : float# -> int#

val lean_float_to_uint16 : float# -> int#

val lean_float_to_uint32 : float# -> int#

val lean_float_to_uint64 : float# -> int64_u

val lean_float_to_usize : float# -> nativeint_u

val lean_float_to_int8 : float# -> int#

val lean_float_to_int16 : float# -> int#

val lean_float_to_int32 : float# -> int#

val lean_float_to_int64 : float# -> int64_u

val lean_float_to_isize : float# -> nativeint_u

val lean_float_to_string : float# -> string

val lean_float_of_bits : int64_u -> float#

val lean_float_to_bits : float# -> int64_u

val lean_float_scaleb : float# -> lean_int -> float#

val lean_float_frexp : float# -> float * lean_int

val lean_float_minimum : float# -> float# -> float#

val lean_float_maximum : float# -> float# -> float#

val lean_float_minimum_number : float# -> float# -> float#

val lean_float_maximum_number : float# -> float# -> float#

val lean_float32_add : float32_u -> float32_u -> float32_u

val lean_float32_sub : float32_u -> float32_u -> float32_u

val lean_float32_mul : float32_u -> float32_u -> float32_u

val lean_float32_div : float32_u -> float32_u -> float32_u

val lean_float32_negate : float32_u -> float32_u

val lean_float32_beq : float32_u -> float32_u -> int#

val lean_float32_decLt : float32_u -> float32_u -> int#

val lean_float32_decLe : float32_u -> float32_u -> int#

val lean_float32_isnan : float32_u -> int#

val lean_float32_isfinite : float32_u -> int#

val lean_float32_isinf : float32_u -> int#

val lean_float32_to_uint8 : float32_u -> int#

val lean_float32_to_uint16 : float32_u -> int#

val lean_float32_to_uint32 : float32_u -> int#

val lean_float32_to_uint64 : float32_u -> int64_u

val lean_float32_to_usize : float32_u -> nativeint_u

val lean_float32_to_int8 : float32_u -> int#

val lean_float32_to_int16 : float32_u -> int#

val lean_float32_to_int32 : float32_u -> int#

val lean_float32_to_int64 : float32_u -> int64_u

val lean_float32_to_isize : float32_u -> nativeint_u

val lean_float32_to_string : float32_u -> string

val lean_float32_of_bits : int# -> float32_u

val lean_float32_to_bits : float32_u -> int#

val lean_float32_scaleb : float32_u -> lean_int -> float32_u

val lean_float32_frexp : float32_u -> float32 * lean_int

val lean_float32_minimum : float32_u -> float32_u -> float32_u

val lean_float32_maximum : float32_u -> float32_u -> float32_u

val lean_float32_minimum_number : float32_u -> float32_u -> float32_u

val lean_float32_maximum_number : float32_u -> float32_u -> float32_u

val lean_uint8_add : int# -> int# -> int#

val lean_uint8_sub : int# -> int# -> int#

val lean_uint8_mul : int# -> int# -> int#

val lean_uint8_div : int# -> int# -> int#

val lean_uint8_mod : int# -> int# -> int#

val lean_uint8_land : int# -> int# -> int#

val lean_uint8_lor : int# -> int# -> int#

val lean_uint8_xor : int# -> int# -> int#

val lean_uint8_shift_left : int# -> int# -> int#

val lean_uint8_shift_right : int# -> int# -> int#

val lean_uint8_complement : int# -> int#

val lean_uint8_neg : int# -> int#

val lean_uint8_log2 : int# -> int#

val lean_uint8_dec_eq : int# -> int# -> int#

val lean_uint8_dec_lt : int# -> int# -> int#

val lean_uint8_dec_le : int# -> int# -> int#

val lean_uint8_to_float : int# -> float#

val lean_uint8_to_float32 : int# -> float32_u

val lean_uint8_to_uint16 : int# -> int#

val lean_uint8_to_uint32 : int# -> int#

val lean_uint8_to_uint64 : int# -> int64_u

val lean_uint8_to_usize : int# -> nativeint_u

val lean_uint16_add : int# -> int# -> int#

val lean_uint16_sub : int# -> int# -> int#

val lean_uint16_mul : int# -> int# -> int#

val lean_uint16_div : int# -> int# -> int#

val lean_uint16_mod : int# -> int# -> int#

val lean_uint16_land : int# -> int# -> int#

val lean_uint16_lor : int# -> int# -> int#

val lean_uint16_xor : int# -> int# -> int#

val lean_uint16_shift_left : int# -> int# -> int#

val lean_uint16_shift_right : int# -> int# -> int#

val lean_uint16_complement : int# -> int#

val lean_uint16_neg : int# -> int#

val lean_uint16_log2 : int# -> int#

val lean_uint16_dec_eq : int# -> int# -> int#

val lean_uint16_dec_lt : int# -> int# -> int#

val lean_uint16_dec_le : int# -> int# -> int#

val lean_uint16_to_float : int# -> float#

val lean_uint16_to_float32 : int# -> float32_u

val lean_uint16_to_uint8 : int# -> int#

val lean_uint16_to_uint32 : int# -> int#

val lean_uint16_to_uint64 : int# -> int64_u

val lean_uint16_to_usize : int# -> nativeint_u

val lean_uint32_add : int# -> int# -> int#

val lean_uint32_sub : int# -> int# -> int#

val lean_uint32_mul : int# -> int# -> int#

val lean_uint32_div : int# -> int# -> int#

val lean_uint32_mod : int# -> int# -> int#

val lean_uint32_land : int# -> int# -> int#

val lean_uint32_lor : int# -> int# -> int#

val lean_uint32_xor : int# -> int# -> int#

val lean_uint32_shift_left : int# -> int# -> int#

val lean_uint32_shift_right : int# -> int# -> int#

val lean_uint32_complement : int# -> int#

val lean_uint32_neg : int# -> int#

val lean_uint32_log2 : int# -> int#

val lean_uint32_dec_eq : int# -> int# -> int#

val lean_uint32_dec_lt : int# -> int# -> int#

val lean_uint32_dec_le : int# -> int# -> int#

val lean_uint32_to_float : int# -> float#

val lean_uint32_to_float32 : int# -> float32_u

val lean_uint32_to_uint8 : int# -> int#

val lean_uint32_to_uint16 : int# -> int#

val lean_uint32_to_uint64 : int# -> int64_u

val lean_uint32_to_usize : int# -> nativeint_u

val lean_uint64_add : int64_u -> int64_u -> int64_u

val lean_uint64_sub : int64_u -> int64_u -> int64_u

val lean_uint64_mul : int64_u -> int64_u -> int64_u

val lean_uint64_div : int64_u -> int64_u -> int64_u

val lean_uint64_mod : int64_u -> int64_u -> int64_u

val lean_uint64_land : int64_u -> int64_u -> int64_u

val lean_uint64_lor : int64_u -> int64_u -> int64_u

val lean_uint64_xor : int64_u -> int64_u -> int64_u

val lean_uint64_shift_left : int64_u -> int64_u -> int64_u

val lean_uint64_shift_right : int64_u -> int64_u -> int64_u

val lean_uint64_complement : int64_u -> int64_u

val lean_uint64_neg : int64_u -> int64_u

val lean_uint64_log2 : int64_u -> int64_u

val lean_uint64_dec_eq : int64_u -> int64_u -> int#

val lean_uint64_dec_lt : int64_u -> int64_u -> int#

val lean_uint64_dec_le : int64_u -> int64_u -> int#

val lean_uint64_to_float : int64_u -> float#

val lean_uint64_to_float32 : int64_u -> float32_u

val lean_uint64_to_uint8 : int64_u -> int#

val lean_uint64_to_uint16 : int64_u -> int#

val lean_uint64_to_uint32 : int64_u -> int#

val lean_uint64_to_usize : int64_u -> nativeint_u

val lean_usize_add : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_sub : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_mul : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_div : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_mod : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_land : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_lor : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_xor : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_shift_left : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_shift_right : nativeint_u -> nativeint_u -> nativeint_u

val lean_usize_complement : nativeint_u -> nativeint_u

val lean_usize_neg : nativeint_u -> nativeint_u

val lean_usize_log2 : nativeint_u -> nativeint_u

val lean_usize_dec_eq : nativeint_u -> nativeint_u -> int#

val lean_usize_dec_lt : nativeint_u -> nativeint_u -> int#

val lean_usize_dec_le : nativeint_u -> nativeint_u -> int#

val lean_usize_to_float : nativeint_u -> float#

val lean_usize_to_float32 : nativeint_u -> float32_u

val lean_usize_to_uint8 : nativeint_u -> int#

val lean_usize_to_uint16 : nativeint_u -> int#

val lean_usize_to_uint32 : nativeint_u -> int#

val lean_usize_to_uint64 : nativeint_u -> int64_u

val lean_int8_add : int# -> int# -> int#

val lean_int8_sub : int# -> int# -> int#

val lean_int8_mul : int# -> int# -> int#

val lean_int8_div : int# -> int# -> int#

val lean_int8_mod : int# -> int# -> int#

val lean_int8_land : int# -> int# -> int#

val lean_int8_lor : int# -> int# -> int#

val lean_int8_xor : int# -> int# -> int#

val lean_int8_shift_left : int# -> int# -> int#

val lean_int8_shift_right : int# -> int# -> int#

val lean_int8_complement : int# -> int#

val lean_int8_neg : int# -> int#

val lean_int8_abs : int# -> int#

val lean_int8_dec_eq : int# -> int# -> int#

val lean_int8_dec_lt : int# -> int# -> int#

val lean_int8_dec_le : int# -> int# -> int#

val lean_int8_to_float : int# -> float#

val lean_int8_to_float32 : int# -> float32_u

val lean_int8_to_int16 : int# -> int#

val lean_int8_to_int32 : int# -> int#

val lean_int8_to_int64 : int# -> int64_u

val lean_int8_to_isize : int# -> nativeint_u

val lean_int16_add : int# -> int# -> int#

val lean_int16_sub : int# -> int# -> int#

val lean_int16_mul : int# -> int# -> int#

val lean_int16_div : int# -> int# -> int#

val lean_int16_mod : int# -> int# -> int#

val lean_int16_land : int# -> int# -> int#

val lean_int16_lor : int# -> int# -> int#

val lean_int16_xor : int# -> int# -> int#

val lean_int16_shift_left : int# -> int# -> int#

val lean_int16_shift_right : int# -> int# -> int#

val lean_int16_complement : int# -> int#

val lean_int16_neg : int# -> int#

val lean_int16_abs : int# -> int#

val lean_int16_dec_eq : int# -> int# -> int#

val lean_int16_dec_lt : int# -> int# -> int#

val lean_int16_dec_le : int# -> int# -> int#

val lean_int16_to_float : int# -> float#

val lean_int16_to_float32 : int# -> float32_u

val lean_int16_to_int8 : int# -> int#

val lean_int16_to_int32 : int# -> int#

val lean_int16_to_int64 : int# -> int64_u

val lean_int16_to_isize : int# -> nativeint_u

val lean_int32_add : int# -> int# -> int#

val lean_int32_sub : int# -> int# -> int#

val lean_int32_mul : int# -> int# -> int#

val lean_int32_div : int# -> int# -> int#

val lean_int32_mod : int# -> int# -> int#

val lean_int32_land : int# -> int# -> int#

val lean_int32_lor : int# -> int# -> int#

val lean_int32_xor : int# -> int# -> int#

val lean_int32_shift_left : int# -> int# -> int#

val lean_int32_shift_right : int# -> int# -> int#

val lean_int32_complement : int# -> int#

val lean_int32_neg : int# -> int#

val lean_int32_abs : int# -> int#

val lean_int32_dec_eq : int# -> int# -> int#

val lean_int32_dec_lt : int# -> int# -> int#

val lean_int32_dec_le : int# -> int# -> int#

val lean_int32_to_float : int# -> float#

val lean_int32_to_float32 : int# -> float32_u

val lean_int32_to_int8 : int# -> int#

val lean_int32_to_int16 : int# -> int#

val lean_int32_to_int64 : int# -> int64_u

val lean_int32_to_isize : int# -> nativeint_u

val lean_int64_add : int64_u -> int64_u -> int64_u

val lean_int64_sub : int64_u -> int64_u -> int64_u

val lean_int64_mul : int64_u -> int64_u -> int64_u

val lean_int64_div : int64_u -> int64_u -> int64_u

val lean_int64_mod : int64_u -> int64_u -> int64_u

val lean_int64_land : int64_u -> int64_u -> int64_u

val lean_int64_lor : int64_u -> int64_u -> int64_u

val lean_int64_xor : int64_u -> int64_u -> int64_u

val lean_int64_shift_left : int64_u -> int64_u -> int64_u

val lean_int64_shift_right : int64_u -> int64_u -> int64_u

val lean_int64_complement : int64_u -> int64_u

val lean_int64_neg : int64_u -> int64_u

val lean_int64_abs : int64_u -> int64_u

val lean_int64_dec_eq : int64_u -> int64_u -> int#

val lean_int64_dec_lt : int64_u -> int64_u -> int#

val lean_int64_dec_le : int64_u -> int64_u -> int#

val lean_int64_to_float : int64_u -> float#

val lean_int64_to_float32 : int64_u -> float32_u

val lean_int64_to_int8 : int64_u -> int#

val lean_int64_to_int16 : int64_u -> int#

val lean_int64_to_int32 : int64_u -> int#

val lean_int64_to_isize : int64_u -> nativeint_u

val lean_isize_add : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_sub : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_mul : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_div : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_mod : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_land : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_lor : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_xor : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_shift_left : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_shift_right : nativeint_u -> nativeint_u -> nativeint_u

val lean_isize_complement : nativeint_u -> nativeint_u

val lean_isize_neg : nativeint_u -> nativeint_u

val lean_isize_abs : nativeint_u -> nativeint_u

val lean_isize_dec_eq : nativeint_u -> nativeint_u -> int#

val lean_isize_dec_lt : nativeint_u -> nativeint_u -> int#

val lean_isize_dec_le : nativeint_u -> nativeint_u -> int#

val lean_isize_to_float : nativeint_u -> float#

val lean_isize_to_float32 : nativeint_u -> float32_u

val lean_isize_to_int8 : nativeint_u -> int#

val lean_isize_to_int16 : nativeint_u -> int#

val lean_isize_to_int32 : nativeint_u -> int#

val lean_isize_to_int64 : nativeint_u -> int64_u

val lean_uint64_mul_hi : int64_u -> int64_u -> int64_u

val lean_uint64_div_wide : int64_u -> int64_u -> int64_u -> int64_u

val lean_uint64_mul_mod : int64_u -> int64_u -> int64_u -> int64_u

val lean_bool_to_uint8 : int# -> int#

val lean_bool_to_uint16 : int# -> int#

val lean_bool_to_uint32 : int# -> int#

val lean_bool_to_uint64 : int# -> int64_u

val lean_bool_to_usize : int# -> nativeint_u

val lean_bool_to_int8 : int# -> int#

val lean_bool_to_int16 : int# -> int#

val lean_bool_to_int32 : int# -> int#

val lean_bool_to_int64 : int# -> int64_u

val lean_bool_to_isize : int# -> nativeint_u

val lean_strict_and : int# -> int# -> int#

val lean_strict_or : int# -> int# -> int#

val lean_uint64_mix_hash : int64_u -> int64_u -> int64_u

val lean_uint32_mix_hash : int# -> int# -> int#

val lean_string_hash : String.t -> int64_u

val lean_string_length : string -> nat

val lean_string_utf8_byte_size : String.t -> nat

val lean_string_append : string -> string -> string

val lean_string_push : String.t -> int# -> string

val lean_string_mk : int list -> string

val lean_string_utf8_get : String.t -> nat -> int#

val lean_string_utf8_get_fast : String.t -> nat -> int#

val lean_string_utf8_get_opt : String.t -> nat -> int option

val lean_string_utf8_get_bang : String.t -> nat -> int#

val lean_string_utf8_next : String.t -> Obj.t -> nat

val lean_string_utf8_next_fast : String.t -> Obj.t -> nat

val lean_string_utf8_prev : String.t -> Obj.t -> nat

val lean_string_utf8_at_end : String.t -> nat -> int#

val lean_string_utf8_extract : String.t -> nat -> nat -> string

val lean_string_utf8_extract_fast : String.t -> nat -> nat -> string

val lean_string_utf8_set : String.t -> nat -> int# -> String.t

val lean_string_is_valid_pos : String.t -> nat -> int#

val lean_string_get_byte_fast : String.t -> nat -> int#

val lean_string_uget_byte_fast : String.t -> nativeint_u -> int#

val lean_string_dec_eq : String.t -> String.t -> int#

val lean_string_dec_lt : String.t -> String.t -> int#

val lean_string_compare : String.t -> String.t -> int#

val lean_string_memcmp : String.t -> String.t -> nat -> nat -> nat -> int#

val lean_string_memcmp_lt : String.t -> String.t -> nat -> nat -> nat -> int#

val lean_string_memcmp_compare :
  String.t -> String.t -> nat -> nat -> nat -> int#

val lean_string_of_usize : nativeint_u -> string

val lean_string_mark_linear : string -> string

val lean_string_propagate_mark : string -> string -> string

val lean_slice_hash : 'a -> int64_u

val lean_string_any : String.t -> (int -> bool) -> int#

val lean_string_contains : String.t -> int# -> int#

val lean_string_foldl : ('a -> int -> 'a) -> 'a -> String.t -> 'a

val lean_string_isempty : String.t -> int#

val lean_string_front : String.t -> int#

val lean_string_isprefixof : string -> string -> int#

val lean_string_posof : String.t -> int# -> nat

val lean_string_nextwhile : String.t -> (int -> bool) -> Obj.t -> nat

val lean_string_offsetofpos : String.t -> nat -> nat

val lean_string_drop : String.t -> nat -> string

val lean_string_dropright : String.t -> nat -> string

val lean_string_pushn : String.t -> int# -> nat -> string

val lean_string_intercalate : string -> string list -> string

val lean_string_trim : String.t -> string

val lean_string_capitalize : String.t -> String.t

val lean_string_pos_min : nat -> nat -> nat

val lean_string_pos_sub : nat -> nat -> nat

val lean_substring_tostring : 'a -> string

val lean_substring_isempty : 'a -> int#

val lean_substring_get : 'a -> nat -> int#

val lean_substring_front : 'a -> int#

val lean_substring_prev : 'a -> Obj.t -> Obj.t

val lean_substring_drop : 'a -> Obj.t -> Obj.t

val lean_substring_extract : 'a -> nat -> nat -> Obj.t

val lean_substring_takewhile : 'a -> (int -> bool) -> Obj.t

val lean_substring_all : 'a -> (int -> bool) -> int#

val lean_substring_beq : 'a -> 'b -> int#

val lean_array_get_size : 'a lean_array -> nat

val lean_array_size : 'a lean_array -> nativeint_u

val lean_array_fget : 'a lean_array -> nat -> 'a

val lean_array_fget_borrowed : 'a lean_array -> nat -> 'a

val lean_array_uget : 'a lean_array -> nativeint_u -> 'a

val lean_array_uget_borrowed : 'a lean_array -> nativeint_u -> 'a

val lean_array_get : 'a -> 'a lean_array -> nat -> 'a

val lean_array_get_borrowed : 'a -> 'a lean_array -> nat -> 'a

val lean_array_fset : 'a lean_array -> nat -> 'a -> 'a lean_array

val lean_array_uset : 'a lean_array -> nativeint_u -> 'a -> 'a lean_array

val lean_array_set : 'a lean_array -> nat -> 'a -> 'a lean_array

val lean_array_push : 'a lean_array -> 'a -> 'a lean_array

val lean_array_pop : 'a lean_array -> 'a lean_array

val lean_array_swap : 'a lean_array -> nat -> nat -> 'a lean_array

val lean_array_fswap : 'a lean_array -> nat -> nat -> 'a lean_array

val lean_mk_empty_array_with_capacity : nat -> 'a lean_array

val lean_mk_array : nat -> 'a -> 'a lean_array

val lean_array_mk : 'a list -> 'a lean_array

val lean_array_to_list : 'a lean_array -> 'a list

val lean_array_mark_linear : 'a lean_array -> 'a lean_array

val lean_array_propagate_mark :
  'a lean_array -> 'b lean_array -> 'b lean_array

type byte_array = Lean_sarray.Byte_array.t

val lean_mk_empty_byte_array : nat -> byte_array

val lean_byte_array_mk : int lean_array -> byte_array

val lean_byte_array_data : byte_array -> int lean_array

val lean_byte_array_size : byte_array -> nat

val lean_byte_array_uget : byte_array -> nativeint_u -> int#

val lean_byte_array_fget : byte_array -> nat -> int#

val lean_byte_array_get : byte_array -> nat -> int#

val lean_byte_array_get_as_nat : byte_array -> nat -> nat

val lean_byte_array_uset : byte_array -> nativeint_u -> int# -> byte_array

val lean_byte_array_fset : byte_array -> nat -> int# -> byte_array

val lean_byte_array_set : byte_array -> nat -> int# -> byte_array

val lean_byte_array_push : byte_array -> int# -> byte_array

val lean_byte_array_replicate : nat -> int# -> byte_array

val lean_byte_array_shrink : byte_array -> nat -> byte_array

val lean_byte_array_copy_slice :
  byte_array -> nat -> byte_array -> nat -> nat -> int# -> byte_array

val lean_byte_array_hash : byte_array -> int64_u

val lean_byte_array_compare : byte_array -> byte_array -> int#

val lean_byte_array_dec_lt : byte_array -> byte_array -> int#

val lean_sarray_dec_eq : byte_array -> byte_array -> int#

val lean_byte_array_uget_uint16_le : byte_array -> nativeint_u -> int#

val lean_byte_array_uget_uint32_le : byte_array -> nativeint_u -> int#

val lean_byte_array_uget_uint64_le : byte_array -> nativeint_u -> int64_u

val lean_byte_array_uset_uint16_le :
  byte_array -> nativeint_u -> int# -> byte_array

val lean_byte_array_uset_uint32_le :
  byte_array -> nativeint_u -> int# -> byte_array

val lean_byte_array_uset_uint64_le :
  byte_array -> nativeint_u -> int64_u -> byte_array

val lean_string_to_utf8 : string -> byte_array

val lean_string_from_utf8_unchecked : byte_array -> string

val lean_string_validate_utf8 : byte_array -> int#

type float_array = Lean_sarray.Float_array.t

val lean_mk_empty_float_array : nat -> float_array

val lean_float_array_mk : float lean_array -> float_array

val lean_float_array_data : float_array -> float lean_array

val lean_float_array_size : float_array -> nat

val lean_float_array_uget : float_array -> nativeint_u -> float#

val lean_float_array_fget : float_array -> nat -> float#

val lean_float_array_get : float_array -> nat -> float#

val lean_float_array_uset :
  float_array -> nativeint_u -> float# -> float_array

val lean_float_array_fset : float_array -> nat -> float# -> float_array

val lean_float_array_set : float_array -> nat -> float# -> float_array

val lean_float_array_push : float_array -> float# -> float_array

val lean_sarray_size : ('a, 'b) Lean_sarray.t -> nativeint_u

val lean_sarray_mark_linear :
  ('a, 'b) Lean_sarray.t -> ('a, 'b) Lean_sarray.t

val lean_sarray_propagate_mark :
  ('a, 'b) Lean_sarray.t -> ('c, 'd) Lean_sarray.t -> ('c, 'd) Lean_sarray.t

val lean_mk_thunk : (unit -> 'a) -> 'a Lean_thunk.t

val lean_thunk_pure : 'a -> 'a Lean_thunk.t

val lean_thunk_get_own : 'a Lean_thunk.t -> 'a

val lean_name_eq : 'a -> 'b -> int#

val lean_level_mk_data : int64_u -> Lean_nat.nat -> int# -> int# -> int64_u

val lean_level_eq : Lean_expr.level -> Lean_expr.level -> int#

val lean_expr_data : Lean_expr.expr -> int64_u

val lean_expr_mk_data :
  int# -> Lean_nat.nat -> int# -> int# -> int# -> int# -> int# -> int64_u

val lean_expr_mk_app_data : int64_u -> int64_u -> int64_u

val lean_expr_has_loose_bvar : Lean_expr.expr -> Lean_nat.nat -> int#

val lean_expr_lift_loose_bvars :
  Lean_expr.expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_expr.expr

val lean_expr_lower_loose_bvars :
  Lean_expr.expr -> Lean_nat.nat -> Lean_nat.nat -> Lean_expr.expr

val lean_expr_instantiate1 :
  Lean_expr.expr -> Lean_expr.expr -> Lean_expr.expr

val lean_expr_instantiate :
  Lean_expr.expr -> Lean_expr.expr lean_array -> Lean_expr.expr

val lean_expr_instantiate_rev :
  Lean_expr.expr -> Lean_expr.expr lean_array -> Lean_expr.expr

val lean_expr_instantiate_range :
  Lean_expr.expr ->
  Lean_nat.nat -> Lean_nat.nat -> Lean_expr.expr lean_array -> Lean_expr.expr

val lean_expr_instantiate_rev_range :
  Lean_expr.expr ->
  Lean_nat.nat -> Lean_nat.nat -> Lean_expr.expr lean_array -> Lean_expr.expr

val lean_expr_abstract :
  Lean_expr.expr -> Lean_expr.expr lean_array -> Lean_expr.expr

val lean_expr_abstract_range :
  Lean_expr.expr ->
  Lean_nat.nat -> Lean_expr.expr lean_array -> Lean_expr.expr

val lean_expr_eqv : Lean_expr.expr -> Lean_expr.expr -> int#

val lean_expr_equal : Lean_expr.expr -> Lean_expr.expr -> int#

val lean_expr_eqv_budgeted :
  Lean_expr.expr -> Lean_expr.expr -> nativeint_u -> int#

val lean_expr_equal_budgeted :
  Lean_expr.expr -> Lean_expr.expr -> nativeint_u -> int#

val lean_expr_quick_lt : Lean_expr.expr -> Lean_expr.expr -> int#

val lean_expr_lt : Lean_expr.expr -> Lean_expr.expr -> int#

val lean_expr_dbg_to_string : Lean_expr.expr -> string

val lean_dbg_trace : string -> (unit -> 'a) -> 'a

val lean_dbg_trace_if_shared : string -> 'a -> 'a

val lean_dbg_stack_trace : (unit -> 'a) -> 'a

val lean_runtime_mark_persistent : 'a -> 'a

val lean_runtime_mark_multi_threaded : 'a -> 'a

val lean_runtime_forget : 'a -> unit

val lean_runtime_hold : 'a -> unit

val lean_runtime_release_free_memory : unit -> unit

val lean_internal_is_stage0 : unit -> int#

val lean_internal_has_llvm_backend : unit -> int#

val lean_internal_get_hardware_concurrency : unit -> int#

val lean_system_platform_windows : unit -> int#

val lean_system_platform_emscripten : unit -> int#

val lean_system_platform_osx : unit -> int#

val lean_system_platform_linux : unit -> int#

val lean_runtime_deep_copy : 'a -> 'a io

val acos : float# -> float#

val acosh : float# -> float#

val asin : float# -> float#

val asinh : float# -> float#

val atan : float# -> float#

val atanh : float# -> float#

val cbrt : float# -> float#

val ceil : float# -> float#

val cos : float# -> float#

val cosh : float# -> float#

val exp : float# -> float#

val exp2 : float# -> float#

val floor : float# -> float#

val log : float# -> float#

val log10 : float# -> float#

val log1p : float# -> float#

val log2 : float# -> float#

val round : float# -> float#

val sin : float# -> float#

val sinh : float# -> float#

val sqrt : float# -> float#

val tan : float# -> float#

val tanh : float# -> float#

val fabs : float# -> float#

val atan2 : float# -> float# -> float#

val pow : float# -> float# -> float#

val fma : float# -> float# -> float# -> float#

val acosf : float32_u -> float32_u

val acoshf : float32_u -> float32_u

val asinf : float32_u -> float32_u

val asinhf : float32_u -> float32_u

val atanf : float32_u -> float32_u

val atanhf : float32_u -> float32_u

val cbrtf : float32_u -> float32_u

val ceilf : float32_u -> float32_u

val cosf : float32_u -> float32_u

val coshf : float32_u -> float32_u

val expf : float32_u -> float32_u

val exp2f : float32_u -> float32_u

val floorf : float32_u -> float32_u

val logf : float32_u -> float32_u

val log10f : float32_u -> float32_u

val log1pf : float32_u -> float32_u

val log2f : float32_u -> float32_u

val roundf : float32_u -> float32_u

val sinf : float32_u -> float32_u

val sinhf : float32_u -> float32_u

val sqrtf : float32_u -> float32_u

val tanf : float32_u -> float32_u

val tanhf : float32_u -> float32_u

val fabsf : float32_u -> float32_u

val atan2f : float32_u -> float32_u -> float32_u

val powf : float32_u -> float32_u -> float32_u

val fmaf : float32_u -> float32_u -> float32_u -> float32_u

val lean_io_read_dir : string -> (string * string) lean_array io

(** Lean's [IO.Process.SpawnArgs]. *)
type spawn_args

val lean_io_process_spawn : spawn_args -> child io

val lean_sharecommon_quick : 'a -> 'a

val lean_void_mk : 'a -> unit

val oxcaml_missing_extern : string -> Obj.t

val oxcaml_missing_extern_closure : string -> Obj.t -> Obj.t

val lean_is_scalar : 'a -> int#

val lean_is_exclusive_obj : 'a -> int#

val lean_ptr_addr : 'a -> nativeint_u

val lean_decode_decimal_lit : string -> nat option

val lean_version_get_major : unit -> nat

val lean_version_get_minor : unit -> nat

val lean_version_get_patch : unit -> nat

val lean_version_get_is_release : unit -> int#

val lean_version_get_special_desc : unit -> string

val lean_manual_get_root : unit -> string

val lean_get_githash : unit -> string

val lean_system_platform_target : unit -> string
