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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Natural numbers and integers for the Lean runtime. The functions that Lean
    code calls are declared in [Lean_nat_intf]. [Lean_runtime] includes them and
    describes how they are called. The other functions are used by the rest of
    the runtime. *)

(* The tagging and boxing primitives of [Lean_prim], re-exported for the modules
   that open [Lean_nat]. *)

(** An [int] as an [int#]. *)
external untag : int -> int# = "%untag_int"

(** An [int#] as an [int]. *)
external tag : int# -> int = "%tag_int"

(** An [int64_u] as a boxed [int64]. *)
external box_int64 : int64_u -> int64 = "%box_int64"

(** A boxed [int64] as an [int64_u]. *)
external unbox_int64 : int64 -> int64_u = "%unbox_int64"

(** A [nativeint_u] as a boxed [nativeint]. *)
external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

(** A boxed [nativeint] as a [nativeint_u]. *)
external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

(** A Lean [Nat]. A number that fits in an OxCaml [int] is represented as that
    immediate. Any other number is a block whose layout is private to this
    module. *)
type nat

(** A Lean [Int], represented in the same way as a [nat]. *)
type lean_int

include Lean_nat_intf.S with type nat := nat and type lean_int := lean_int

(** Whether the natural number is an immediate. *)
val is_small : nat -> bool @@ portable

(** Whether the integer is an immediate. *)
val int_is_small : lean_int -> bool

(** Whether an [Int] is negative. *)
val int_is_neg : lean_int -> bool

(** The number of bits of a non-negative [int] up to and including its highest
    set bit. Zero for zero. *)
val bit_length : int -> int

(** Whether a natural number is zero. *)
val is_zero : nat -> bool

(** The [Nat] denoted by a string of decimal digits, or [None] if the string is
    empty or contains any other character. *)
val nat_of_decimal : string -> nat option

(** The natural number denoted by the decimal digits of a string between two
    byte offsets, ignoring underscores. The characters between the offsets must
    be digits and underscores, and the first must be a digit. *)
val nat_of_digits : string -> int -> int -> nat

(** As [nat_of_decimal], for an [Int]. The digits may be preceded by [-]. *)
val int_of_decimal : string -> lean_int option

(** An [int], which must not be negative, as a [Nat]. *)
val nat_of_int : int -> nat

(** The value of a [Nat], which must be an immediate. *)
val small_nat_to_int : nat -> int @@ portable

(** An [int] as an [Int]. *)
val int_of_int : int -> lean_int

(** The value of an [Int], which must be an immediate. *)
val small_int_to_int : lean_int -> int

(** The value of a [Nat], if it is an immediate. *)
val nat_to_int_opt : nat -> int option

(** The value of an [Int], if it is an immediate. *)
val int_to_int_opt : lean_int -> int option

(** The decimal digits of a [Nat]. *)
val nat_to_decimal : nat -> string

(** The decimal form of an [Int], with [-] if it is negative. *)
val int_to_decimal : lean_int -> string

(** A [Nat] as an index, where a big [Nat] is out of bounds for every array and
    string. *)
val index : nat -> int

(** A [Nat] as a number of elements to allocate, where no block holds more than
    [limit] elements. As in Lean, any number that cannot be allocated ends the
    program with an out-of-memory error, and is never truncated to a smaller
    number. *)
val count : nat -> limit:int -> int

(** As [count], for elements of one word each. Lean reads their number from a
    [Nat] below [2^below_bits]. A number from [2^61 - 3] to [2^below_bits - 1]
    ends the program with Lean's panic for an integer overflow, not with the
    out-of-memory error. *)
val count_words : nat -> limit:int -> below_bits:int -> int
