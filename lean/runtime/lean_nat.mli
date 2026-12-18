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

(** Natural numbers and integers for the Lean runtime. [Lean_runtime] includes
    this module: see there for how the functions named [lean_...] are called.
    The others are for the rest of the runtime. *)

(** How unboxed numbers are boxed, for the rest of the runtime. *)

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

external box_int64 : int64_u -> int64 = "%box_int64"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

(** Ends the program for an internal error of the runtime, as Lean's
    [lean_internal_panic] does, from any domain: prints
    [INTERNAL PANIC: message] on the standard error of the process, then aborts
    if [LEAN_ABORT_ON_PANIC] is set, and otherwise exits with status 1. *)
val internal_panic : string -> 'a @@ portable

(** Writes a line to standard error and flushes it. The line and its end are
    one write to the channel. *)
val prerr_line : string -> unit @@ portable

(** Blocks this domain for ever. *)
val sleep_forever : unit -> 'a @@ portable

(** Ends the program as Lean does when the stack of any thread overflows: prints
    [Stack overflow detected. Aborting.] on standard error and aborts. *)
val stack_overflow : unit -> 'a @@ portable

(** Ends the program with SIGABRT, as C's [abort]. *)
val abort : unit -> 'a @@ portable

(** Claims the end of the process for this domain, before it ends the process
    in any way: the first domain to claim it is its only owner. Blocks for
    ever if another domain owns it already, until that domain has ended the
    process; otherwise returns whether this domain owned it already. *)
val claim_exit : unit -> bool @@ portable

(** For [Lean_task.finalize]: whether to wait for the tasks before the process
    ends, which is when nothing has claimed its end. [false] if this domain
    has (it does not wait for the tasks), and blocks for ever if another
    domain has. *)
val wait_for_tasks_at_exit : unit -> bool @@ portable

(** Ends the process with [status] as Lean's C [exit] does, without waiting
    for the tasks, once it has claimed it ([claim_exit]). On the main domain
    it calls [exit], which flushes the channels and runs the functions given
    to [at_exit]. The standard library runs those on the main domain only, so
    on another domain it flushes standard output and standard error and ends
    the process, running no such function. *)
val exit_now : int -> 'a @@ portable

(** A [Nat] or an [Int] that fits an OxCaml [int] is that immediate, and any
    other is a block that only this module reads. The rest of the runtime
    tests for the immediates itself, so the types are not abstract. *)
type nat = Obj.t

type lean_int = Obj.t

(** Whether the number is an immediate. *)
val is_small : Obj.t -> bool

(** The value of a number that is an immediate. *)
val small : Obj.t -> int

val int_is_neg : Obj.t -> bool

(** The number of bits of a non-negative [int] up to its highest bit set:
    zero for zero. *)
val bit_length : int -> int

val is_zero : Obj.t -> bool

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

val nat_of_decimal : string -> nat option

val oxcaml_cstr_to_nat : string -> nat

(** A Lean [String.Slice]. *)
type slice

val lean_string_slice_to_nat : slice -> nat option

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

val int_of_decimal : string -> lean_int option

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

val lean_int8_of_int : lean_int -> int#

val lean_int16_of_int : lean_int -> int#

val lean_int32_of_int : lean_int -> int#

val lean_int64_of_int : lean_int -> int64_u

val lean_isize_of_int : lean_int -> nativeint_u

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

val nat_of_int : int -> nat

val small_nat_to_int : nat -> int

val int_of_int : int -> lean_int

val to_int_opt : Obj.t -> int option

val nat_to_decimal : nat -> string

val int_to_decimal : lean_int -> string
