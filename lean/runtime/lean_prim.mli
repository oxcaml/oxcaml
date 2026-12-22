(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** Primitives shared by the modules of the runtime: tagging and boxing of
    numbers, arithmetic on untagged and unboxed numbers, and conversions between
    the representations of Lean's scalar types. *)

(** An [int#] as an [int]. *)
external tag : int# -> int = "%tag_int"

(** An [int] as an [int#]. *)
external untag : int -> int# = "%untag_int"

(** An [int64_u] as a boxed [int64]. *)
external box_int64 : int64_u -> int64 = "%box_int64"

(** A boxed [int64] as an [int64_u]. *)
external unbox_int64 : int64 -> int64_u = "%unbox_int64"

(** A [nativeint_u] as a boxed [nativeint]. *)
external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

(** A boxed [nativeint] as a [nativeint_u]. *)
external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

(** A [float#] as a boxed [float]. *)
external box_float : float# -> float = "%box_float"

(** A boxed [float] as a [float#]. *)
external unbox_float : float -> float# = "%unbox_float"

(** A [float32_u] as a boxed [float32]. *)
external box_float32 : float32_u -> float32 = "%box_float32"

(** A boxed [float32] as a [float32_u]. *)
external unbox_float32 : float32 -> float32_u = "%unbox_float32"

(** A Lean value of type ['a] as a [Lean_value.t]. *)
val of_value : Lean_value.t -> 'a

(** A [Lean_value.t] as a Lean value of type ['a]. *)
val to_value : 'a -> Lean_value.t

(** Arithmetic on untagged integers. The divisions do not check for a zero
    divisor. *)
module Int_u : sig
  external add : int# -> int# -> int# = "%int#_add"

  external sub : int# -> int# -> int# = "%int#_sub"

  external mul : int# -> int# -> int# = "%int#_mul"

  external unsafe_div : int# -> int# -> int# = "%int#_unsafe_div"

  external unsafe_rem : int# -> int# -> int# = "%int#_unsafe_mod"

  external logand : int# -> int# -> int# = "%int#_and"

  external logor : int# -> int# -> int# = "%int#_or"

  external logxor : int# -> int# -> int# = "%int#_xor"

  external shift_left : int# -> int -> int# = "%int#_lsl"

  external shift_right : int# -> int -> int# = "%int#_asr"

  external shift_right_logical : int# -> int -> int# = "%int#_lsr"

  external equal : int# -> int# -> bool = "%int#_equal"

  external lt : int# -> int# -> bool = "%int#_lessthan"

  external le : int# -> int# -> bool = "%int#_lessequal"
end

(** Arithmetic on unboxed 64-bit integers. The divisions do not check for a zero
    divisor. *)
module Int64_u : sig
  external equal : int64_u -> int64_u -> bool = "%int64#_equal"

  external unsafe_div : int64_u -> int64_u -> int64_u = "%int64#_unsafe_div"

  external unsafe_rem : int64_u -> int64_u -> int64_u = "%int64#_unsafe_mod"

  external unsafe_unsigned_div : int64_u -> int64_u -> int64_u
    = "%int64#_unsafe_unsigned_div"

  external unsafe_unsigned_rem : int64_u -> int64_u -> int64_u
    = "%int64#_unsafe_unsigned_mod"

  external unsigned_lt : int64_u -> int64_u -> bool
    = "%int64#_unsigned_lessthan"

  external unsigned_le : int64_u -> int64_u -> bool
    = "%int64#_unsigned_lessequal"
end

(** Arithmetic on unboxed native integers. The divisions do not check for a zero
    divisor. *)
module Nativeint_u : sig
  external equal : nativeint_u -> nativeint_u -> bool = "%nativeint#_equal"

  external unsafe_div : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_div"

  external unsafe_rem : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_mod"

  external unsafe_unsigned_div : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_unsigned_div"

  external unsafe_unsigned_rem : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_unsigned_mod"

  external unsigned_lt : nativeint_u -> nativeint_u -> bool
    = "%nativeint#_unsigned_lessthan"

  external unsigned_le : nativeint_u -> nativeint_u -> bool
    = "%nativeint#_unsigned_lessequal"
end

(** A [bool] as a Lean [Bool]: 1 or 0. *)
val of_bool : bool -> int#

(** A Lean [Bool] as a [bool]. *)
val to_bool : int# -> bool

(** The low 8 bits of an [int]. *)
val low8 : int -> int#

(** The low 16 bits of an [int]. *)
val low16 : int -> int#

(** The low 32 bits of an [int]. *)
val low32 : int -> int#

(** The low 8 bits of an [int#]. *)
val mask8 : int# -> int#

(** The low 16 bits of an [int#]. *)
val mask16 : int# -> int#

(** The low 32 bits of an [int#]. *)
val mask32 : int# -> int#

(** The amount of a shift: the low bits of [b] selected by [mask]. *)
val shift : int# -> int -> int

(** The signed value of the bits of an [Int8]. *)
val sign_extend8 : int# -> int

(** The signed value of the bits of an [Int16]. *)
val sign_extend16 : int# -> int

(** The signed value of the bits of an [Int32]. *)
val sign_extend32 : int# -> int

(** As [sign_extend8], untagged. *)
val sign_extend8_u : int# -> int#

(** As [sign_extend16], untagged. *)
val sign_extend16_u : int# -> int#

(** As [sign_extend32], untagged. *)
val sign_extend32_u : int# -> int#

val int64_u_of_int : int -> int64_u

val nativeint_u_of_int : int -> nativeint_u

(** A [USize] as an index, where any value above [max_int] is out of bounds. *)
val usize_to_int : nativeint_u -> int

external float32_of_float : float -> float32 = "%float32offloat"

external float_of_float32 : float32 -> float = "%floatoffloat32"

external float32_of_int : int -> float32 = "%float32ofint"

external float32_of_int64_boxed : int64 -> float32
  = "caml_float32_of_int64_bytecode" "caml_float32_of_int64"
[@@unboxed] [@@noalloc]

external float32_of_bits : int32 -> float32
  = "caml_float32_of_bits_bytecode" "caml_float32_of_bits"
[@@unboxed] [@@noalloc]

external float32_to_bits : float32 -> int32
  = "caml_float32_to_bits_bytecode" "caml_float32_to_bits"
[@@unboxed] [@@noalloc]

external f32_add : float32 -> float32 -> float32 = "%addfloat32"

external f32_sub : float32 -> float32 -> float32 = "%subfloat32"

external f32_mul : float32 -> float32 -> float32 = "%mulfloat32"

external f32_div : float32 -> float32 -> float32 = "%divfloat32"

external f32_neg : float32 -> float32 = "%negfloat32"

external f32_abs : float32 -> float32 = "%absfloat32"

external f32_eq : float32 -> float32 -> bool = "%eqfloat32"

external f32_lt : float32 -> float32 -> bool = "%ltfloat32"

external f32_le : float32 -> float32 -> bool = "%lefloat32"

(** A [Float32] as a [float], which is exact. *)
val f32 : float32_u -> float

(** A [float] rounded to a [Float32]. *)
val uf32 : float -> float32_u

val float_of_int_u : int -> float#

val float32_of_int_u : int -> float32_u

val float32_of_int64 : int64 -> float32_u

(** A [UInt64], given as its bits, as a [float]. *)
val float_of_uint64 : int64 -> float

(** A [UInt64], given as its bits, as a [Float32]. *)
val float32_of_uint64 : int64 -> float32_u

(** Whether a character is a decimal digit. *)
val is_digit : char -> bool

(** The byte of a string at a position, as an [int]. The position must be at
    least 0 and less than the length of the string. This is not checked. *)
val byte_at : string -> int -> int

(** An [Ordering] from the result of a comparison function. *)
val ordering : int -> int#

(** Compares the [len] bytes of two strings from the given positions, as C's
    [memcmp] does. The result is 1 if either string has fewer bytes. *)
val memcmp : string -> string -> int -> int -> int -> int
