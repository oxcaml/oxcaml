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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Primitives shared by the modules of the runtime: tagging and boxing of
   numbers, arithmetic on untagged and unboxed numbers, and conversions between
   the representations of Lean's scalar types. *)

type lean_bool = int#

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

(* A [Lean_value.t] as a Lean value of type ['a], and back. *)
let[@inline] of_value (x : Lean_value.t) : 'a = Obj.obj (Lean_value.to_obj x)

let[@inline] to_value (x : 'a) : Lean_value.t =
  Lean_value.unsafe_from_obj (Obj.repr x)

(* Arithmetic directly on untagged and unboxed integers. On the tagged or boxed
   forms, it costs instructions that the optimiser does not remove, and the
   unsigned operations of [Int64] and [Nativeint] are not single instructions.
   The divisions here do not check for a zero divisor, so they must only be
   applied where the divisor has just been compared with zero. *)

module Int_u = struct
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

module Int64_u = struct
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

module Nativeint_u = struct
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

let[@inline] of_bool b = untag (Bool.to_int b)

let[@inline] to_bool b = tag b <> 0

let[@inline] low8 x = untag (x land 0xff)

let[@inline] low16 x = untag (x land 0xffff)

let[@inline] low32 x = untag (x land 0xffff_ffff)

let[@inline] mask8 x = Int_u.logand x (untag 0xff)

let[@inline] mask16 x = Int_u.logand x (untag 0xffff)

let[@inline] mask32 x = Int_u.logand x (untag 0xffff_ffff)

let[@inline] shift b mask = tag (Int_u.logand b (untag mask))

let[@inline] sign_extend8 a = (tag a lxor 0x80) - 0x80

let[@inline] sign_extend16 a = (tag a lxor 0x8000) - 0x8000

let[@inline] sign_extend32 a = (tag a lxor 0x8000_0000) - 0x8000_0000

(* The signed value of the bits of an [Int8], [Int16] or [Int32], untagged. *)

let[@inline] sign_extend8_u a =
  Int_u.sub (Int_u.logxor a (untag 0x80)) (untag 0x80)

let[@inline] sign_extend16_u a =
  Int_u.sub (Int_u.logxor a (untag 0x8000)) (untag 0x8000)

let[@inline] sign_extend32_u a =
  Int_u.sub (Int_u.logxor a (untag 0x8000_0000)) (untag 0x8000_0000)

let[@inline] int64_u_of_int i = unbox_int64 (Int64.of_int i)

let[@inline] nativeint_u_of_int i = unbox_nativeint (Nativeint.of_int i)

let[@inline] usize_to_int i =
  let n = box_nativeint i in
  if Nativeint.compare n 0n < 0
  then max_int
  else
    let i = Nativeint.to_int n in
    if i < 0 then max_int else i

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

let[@inline] f32 a = float_of_float32 (box_float32 a)

let[@inline] uf32 a = unbox_float32 (float32_of_float a)

let[@inline] float_of_int_u i = unbox_float (Float.of_int i)

let[@inline] float32_of_int_u i = unbox_float32 (float32_of_int i)

let[@inline] float32_of_int64 i = unbox_float32 (float32_of_int64_boxed i)

(* Unsigned conversions round only once: the halved value keeps the lost bit as
   a sticky bit. *)
let float_of_uint64 i =
  if Int64.compare i 0L >= 0
  then Int64.to_float i
  else
    let h = Int64.logor (Int64.shift_right_logical i 1) (Int64.logand i 1L) in
    2. *. Int64.to_float h

let float32_of_uint64 i =
  if Int64.compare i 0L >= 0
  then float32_of_int64 i
  else
    let h = Int64.logor (Int64.shift_right_logical i 1) (Int64.logand i 1L) in
    let h = float32_of_int64_boxed h in
    unbox_float32 (f32_add h h)

let[@inline] is_digit c = c >= '0' && c <= '9'

let[@inline] byte_at s i = Char.code (String.unsafe_get s i)

let[@inline] ordering c = untag (if c < 0 then 0 else if c = 0 then 1 else 2)

let rec memcmp_from a b apos bpos len i =
  if i >= len
  then 0
  else
    let c = Int.compare (byte_at a (apos + i)) (byte_at b (bpos + i)) in
    if c <> 0 then c else memcmp_from a b apos bpos len (i + 1)

let memcmp a b apos bpos len =
  if len > String.length a - apos || len > String.length b - bpos
  then 1
  else memcmp_from a b apos bpos len 0
