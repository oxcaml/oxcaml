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

(* The fixed-width integers, from [UInt8] to [ISize], and [Bool]. *)

open Lean_prim
open Lean_nat
open Lean_hash

(* The position of the highest set bit of [n], which must not be negative, or
   zero for zero. *)
let log2_int n = Int.max 0 (bit_length n - 1)

let log2_int64 n =
  if Int64.compare n 0L < 0
  then 63
  else if Int64.compare n 2L < 0
  then 0
  else 1 + log2_int (Int64.to_int (Int64.shift_right_logical n 1))

let log2_nativeint n = log2_int64 (Int64.of_nativeint n)

(* Fixed-width integers *)

(* [UInt8] *)

let[@inline] lean_uint8_add a b = mask8 (Int_u.add a b)

let[@inline] lean_uint8_sub a b = mask8 (Int_u.sub a b)

let[@inline] lean_uint8_mul a b = mask8 (Int_u.mul a b)

let[@inline] lean_uint8_div a b =
  if Int_u.equal b (untag 0) then untag 0 else mask8 (Int_u.unsafe_div a b)

let[@inline] lean_uint8_mod a b =
  if Int_u.equal b (untag 0) then a else mask8 (Int_u.unsafe_rem a b)

let[@inline] lean_uint8_land a b = mask8 (Int_u.logand a b)

let[@inline] lean_uint8_lor a b = mask8 (Int_u.logor a b)

let[@inline] lean_uint8_xor a b = mask8 (Int_u.logxor a b)

let[@inline] lean_uint8_shift_left a b = mask8 (Int_u.shift_left a (shift b 7))

let[@inline] lean_uint8_shift_right a b =
  mask8 (Int_u.shift_right_logical a (shift b 7))

let[@inline] lean_uint8_complement a = mask8 (Int_u.logxor a (untag (-1)))

let[@inline] lean_uint8_neg a = mask8 (Int_u.sub (untag 0) a)

let[@inline] lean_uint8_log2 a = untag (log2_int (tag a))

let[@inline] lean_uint8_dec_eq a b = of_bool (Int_u.equal a b)

let[@inline] lean_uint8_dec_lt a b = of_bool (Int_u.lt a b)

let[@inline] lean_uint8_dec_le a b = of_bool (Int_u.le a b)

let[@inline] lean_uint8_to_float a = float_of_int_u (tag a)

let[@inline] lean_uint8_to_float32 a = float32_of_int_u (tag a)

let[@inline] lean_uint8_to_uint16 (a : int#) = a

let[@inline] lean_uint8_to_uint32 (a : int#) = a

let[@inline] lean_uint8_to_uint64 a = int64_u_of_int (tag a)

let[@inline] lean_uint8_to_usize a = nativeint_u_of_int (tag a)

(* [UInt16] *)

let[@inline] lean_uint16_add a b = mask16 (Int_u.add a b)

let[@inline] lean_uint16_sub a b = mask16 (Int_u.sub a b)

let[@inline] lean_uint16_mul a b = mask16 (Int_u.mul a b)

let[@inline] lean_uint16_div a b =
  if Int_u.equal b (untag 0) then untag 0 else mask16 (Int_u.unsafe_div a b)

let[@inline] lean_uint16_mod a b =
  if Int_u.equal b (untag 0) then a else mask16 (Int_u.unsafe_rem a b)

let[@inline] lean_uint16_land a b = mask16 (Int_u.logand a b)

let[@inline] lean_uint16_lor a b = mask16 (Int_u.logor a b)

let[@inline] lean_uint16_xor a b = mask16 (Int_u.logxor a b)

let[@inline] lean_uint16_shift_left a b =
  mask16 (Int_u.shift_left a (shift b 15))

let[@inline] lean_uint16_shift_right a b =
  mask16 (Int_u.shift_right_logical a (shift b 15))

let[@inline] lean_uint16_complement a = mask16 (Int_u.logxor a (untag (-1)))

let[@inline] lean_uint16_neg a = mask16 (Int_u.sub (untag 0) a)

let[@inline] lean_uint16_log2 a = untag (log2_int (tag a))

let[@inline] lean_uint16_dec_eq a b = of_bool (Int_u.equal a b)

let[@inline] lean_uint16_dec_lt a b = of_bool (Int_u.lt a b)

let[@inline] lean_uint16_dec_le a b = of_bool (Int_u.le a b)

let[@inline] lean_uint16_to_float a = float_of_int_u (tag a)

let[@inline] lean_uint16_to_float32 a = float32_of_int_u (tag a)

let[@inline] lean_uint16_to_uint8 a = low8 (tag a)

let[@inline] lean_uint16_to_uint32 (a : int#) = a

let[@inline] lean_uint16_to_uint64 a = int64_u_of_int (tag a)

let[@inline] lean_uint16_to_usize a = nativeint_u_of_int (tag a)

(* [UInt32] *)

let[@inline] lean_uint32_add a b = mask32 (Int_u.add a b)

let[@inline] lean_uint32_sub a b = mask32 (Int_u.sub a b)

let[@inline] lean_uint32_mul a b = mask32 (Int_u.mul a b)

let[@inline] lean_uint32_div a b =
  if Int_u.equal b (untag 0) then untag 0 else mask32 (Int_u.unsafe_div a b)

let[@inline] lean_uint32_mod a b =
  if Int_u.equal b (untag 0) then a else mask32 (Int_u.unsafe_rem a b)

let[@inline] lean_uint32_land a b = mask32 (Int_u.logand a b)

let[@inline] lean_uint32_lor a b = mask32 (Int_u.logor a b)

let[@inline] lean_uint32_xor a b = mask32 (Int_u.logxor a b)

let[@inline] lean_uint32_shift_left a b =
  mask32 (Int_u.shift_left a (shift b 31))

let[@inline] lean_uint32_shift_right a b =
  mask32 (Int_u.shift_right_logical a (shift b 31))

let[@inline] lean_uint32_complement a = mask32 (Int_u.logxor a (untag (-1)))

let[@inline] lean_uint32_neg a = mask32 (Int_u.sub (untag 0) a)

let[@inline] lean_uint32_log2 a = untag (log2_int (tag a))

let[@inline] lean_uint32_dec_eq a b = of_bool (Int_u.equal a b)

let[@inline] lean_uint32_dec_lt a b = of_bool (Int_u.lt a b)

let[@inline] lean_uint32_dec_le a b = of_bool (Int_u.le a b)

let[@inline] lean_uint32_to_float a = float_of_int_u (tag a)

let[@inline] lean_uint32_to_float32 a = float32_of_int_u (tag a)

let[@inline] lean_uint32_to_uint8 a = low8 (tag a)

let[@inline] lean_uint32_to_uint16 a = low16 (tag a)

let[@inline] lean_uint32_to_uint64 a = int64_u_of_int (tag a)

let[@inline] lean_uint32_to_usize a = nativeint_u_of_int (tag a)

(* [UInt64] *)

let[@inline] lean_uint64_add a b =
  unbox_int64 (Int64.add (box_int64 a) (box_int64 b))

let[@inline] lean_uint64_sub a b =
  unbox_int64 (Int64.sub (box_int64 a) (box_int64 b))

let[@inline] lean_uint64_mul a b =
  unbox_int64 (Int64.mul (box_int64 a) (box_int64 b))

let[@inline] lean_uint64_div a b =
  if Int64_u.equal b (unbox_int64 0L)
  then unbox_int64 0L
  else Int64_u.unsafe_unsigned_div a b

let[@inline] lean_uint64_mod a b =
  if Int64_u.equal b (unbox_int64 0L)
  then a
  else Int64_u.unsafe_unsigned_rem a b

let[@inline] lean_uint64_land a b =
  unbox_int64 (Int64.logand (box_int64 a) (box_int64 b))

let[@inline] lean_uint64_lor a b =
  unbox_int64 (Int64.logor (box_int64 a) (box_int64 b))

let[@inline] lean_uint64_xor a b =
  unbox_int64 (Int64.logxor (box_int64 a) (box_int64 b))

let[@inline] lean_uint64_shift_left a b =
  unbox_int64
    (Int64.shift_left (box_int64 a) (Int64.to_int (box_int64 b) land 63))

let[@inline] lean_uint64_shift_right a b =
  unbox_int64
    (Int64.shift_right_logical (box_int64 a)
       (Int64.to_int (box_int64 b) land 63))

let[@inline] lean_uint64_complement a = unbox_int64 (Int64.lognot (box_int64 a))

let[@inline] lean_uint64_neg a = unbox_int64 (Int64.neg (box_int64 a))

let[@inline] lean_uint64_log2 a =
  unbox_int64 (Int64.of_int (log2_int64 (box_int64 a)))

let[@inline] lean_uint64_dec_eq a b =
  of_bool (Int64.equal (box_int64 a) (box_int64 b))

let[@inline] lean_uint64_dec_lt a b = of_bool (Int64_u.unsigned_lt a b)

let[@inline] lean_uint64_dec_le a b = of_bool (Int64_u.unsigned_le a b)

let[@inline] lean_uint64_to_float a =
  unbox_float (float_of_uint64 (box_int64 a))

let[@inline] lean_uint64_to_float32 a = float32_of_uint64 (box_int64 a)

let[@inline] lean_uint64_to_uint8 a = low8 (Int64.to_int (box_int64 a))

let[@inline] lean_uint64_to_uint16 a = low16 (Int64.to_int (box_int64 a))

let[@inline] lean_uint64_to_uint32 a = low32 (Int64.to_int (box_int64 a))

let[@inline] lean_uint64_to_usize a =
  unbox_nativeint (Int64.to_nativeint (box_int64 a))

(* [USize] *)

let[@inline] lean_usize_add a b =
  unbox_nativeint (Nativeint.add (box_nativeint a) (box_nativeint b))

let[@inline] lean_usize_sub a b =
  unbox_nativeint (Nativeint.sub (box_nativeint a) (box_nativeint b))

let[@inline] lean_usize_mul a b =
  unbox_nativeint (Nativeint.mul (box_nativeint a) (box_nativeint b))

let[@inline] lean_usize_div a b =
  if Nativeint_u.equal b (unbox_nativeint 0n)
  then unbox_nativeint 0n
  else Nativeint_u.unsafe_unsigned_div a b

let[@inline] lean_usize_mod a b =
  if Nativeint_u.equal b (unbox_nativeint 0n)
  then a
  else Nativeint_u.unsafe_unsigned_rem a b

let[@inline] lean_usize_land a b =
  unbox_nativeint (Nativeint.logand (box_nativeint a) (box_nativeint b))

let[@inline] lean_usize_lor a b =
  unbox_nativeint (Nativeint.logor (box_nativeint a) (box_nativeint b))

let[@inline] lean_usize_xor a b =
  unbox_nativeint (Nativeint.logxor (box_nativeint a) (box_nativeint b))

let[@inline] lean_usize_shift_left a b =
  unbox_nativeint
    (Nativeint.shift_left (box_nativeint a)
       (Nativeint.to_int (box_nativeint b) land 63))

let[@inline] lean_usize_shift_right a b =
  unbox_nativeint
    (Nativeint.shift_right_logical (box_nativeint a)
       (Nativeint.to_int (box_nativeint b) land 63))

let[@inline] lean_usize_complement a =
  unbox_nativeint (Nativeint.lognot (box_nativeint a))

let[@inline] lean_usize_neg a =
  unbox_nativeint (Nativeint.neg (box_nativeint a))

let[@inline] lean_usize_log2 a =
  unbox_nativeint (Nativeint.of_int (log2_nativeint (box_nativeint a)))

let[@inline] lean_usize_dec_eq a b =
  of_bool (Nativeint.equal (box_nativeint a) (box_nativeint b))

let[@inline] lean_usize_dec_lt a b = of_bool (Nativeint_u.unsigned_lt a b)

let[@inline] lean_usize_dec_le a b = of_bool (Nativeint_u.unsigned_le a b)

let[@inline] lean_usize_to_float a =
  unbox_float (float_of_uint64 (Int64.of_nativeint (box_nativeint a)))

let[@inline] lean_usize_to_float32 a =
  float32_of_uint64 (Int64.of_nativeint (box_nativeint a))

let[@inline] lean_usize_to_uint8 a = low8 (Nativeint.to_int (box_nativeint a))

let[@inline] lean_usize_to_uint16 a = low16 (Nativeint.to_int (box_nativeint a))

let[@inline] lean_usize_to_uint32 a = low32 (Nativeint.to_int (box_nativeint a))

let[@inline] lean_usize_to_uint64 a =
  unbox_int64 (Int64.of_nativeint (box_nativeint a))

(* [Int8], represented as [UInt8] *)

let[@inline] lean_int8_add a b = mask8 (Int_u.add a b)

let[@inline] lean_int8_sub a b = mask8 (Int_u.sub a b)

let[@inline] lean_int8_mul a b = mask8 (Int_u.mul a b)

let[@inline] lean_int8_div a b =
  if Int_u.equal b (untag 0)
  then untag 0
  else mask8 (Int_u.unsafe_div (sign_extend8_u a) (sign_extend8_u b))

let[@inline] lean_int8_mod a b =
  if Int_u.equal b (untag 0)
  then a
  else mask8 (Int_u.unsafe_rem (sign_extend8_u a) (sign_extend8_u b))

let[@inline] lean_int8_land a b = mask8 (Int_u.logand a b)

let[@inline] lean_int8_lor a b = mask8 (Int_u.logor a b)

let[@inline] lean_int8_xor a b = mask8 (Int_u.logxor a b)

let[@inline] lean_int8_shift_left a b = mask8 (Int_u.shift_left a (shift b 7))

let[@inline] lean_int8_shift_right a b =
  mask8 (Int_u.shift_right (sign_extend8_u a) (shift b 7))

let[@inline] lean_int8_complement a = mask8 (Int_u.logxor a (untag (-1)))

let[@inline] lean_int8_neg a = mask8 (Int_u.sub (untag 0) a)

let[@inline] lean_int8_abs a = low8 (abs (sign_extend8 a))

let[@inline] lean_int8_dec_eq a b = of_bool (Int_u.equal a b)

let[@inline] lean_int8_dec_lt a b =
  of_bool (Int_u.lt (sign_extend8_u a) (sign_extend8_u b))

let[@inline] lean_int8_dec_le a b =
  of_bool (Int_u.le (sign_extend8_u a) (sign_extend8_u b))

let[@inline] lean_int8_to_float a = float_of_int_u (sign_extend8 a)

let[@inline] lean_int8_to_float32 a = float32_of_int_u (sign_extend8 a)

let[@inline] lean_int8_to_int16 a = low16 (sign_extend8 a)

let[@inline] lean_int8_to_int32 a = low32 (sign_extend8 a)

let[@inline] lean_int8_to_int64 a = int64_u_of_int (sign_extend8 a)

let[@inline] lean_int8_to_isize a = nativeint_u_of_int (sign_extend8 a)

(* [Int16], represented as [UInt16] *)

let[@inline] lean_int16_add a b = mask16 (Int_u.add a b)

let[@inline] lean_int16_sub a b = mask16 (Int_u.sub a b)

let[@inline] lean_int16_mul a b = mask16 (Int_u.mul a b)

let[@inline] lean_int16_div a b =
  if Int_u.equal b (untag 0)
  then untag 0
  else mask16 (Int_u.unsafe_div (sign_extend16_u a) (sign_extend16_u b))

let[@inline] lean_int16_mod a b =
  if Int_u.equal b (untag 0)
  then a
  else mask16 (Int_u.unsafe_rem (sign_extend16_u a) (sign_extend16_u b))

let[@inline] lean_int16_land a b = mask16 (Int_u.logand a b)

let[@inline] lean_int16_lor a b = mask16 (Int_u.logor a b)

let[@inline] lean_int16_xor a b = mask16 (Int_u.logxor a b)

let[@inline] lean_int16_shift_left a b =
  mask16 (Int_u.shift_left a (shift b 15))

let[@inline] lean_int16_shift_right a b =
  mask16 (Int_u.shift_right (sign_extend16_u a) (shift b 15))

let[@inline] lean_int16_complement a = mask16 (Int_u.logxor a (untag (-1)))

let[@inline] lean_int16_neg a = mask16 (Int_u.sub (untag 0) a)

let[@inline] lean_int16_abs a = low16 (abs (sign_extend16 a))

let[@inline] lean_int16_dec_eq a b = of_bool (Int_u.equal a b)

let[@inline] lean_int16_dec_lt a b =
  of_bool (Int_u.lt (sign_extend16_u a) (sign_extend16_u b))

let[@inline] lean_int16_dec_le a b =
  of_bool (Int_u.le (sign_extend16_u a) (sign_extend16_u b))

let[@inline] lean_int16_to_float a = float_of_int_u (sign_extend16 a)

let[@inline] lean_int16_to_float32 a = float32_of_int_u (sign_extend16 a)

let[@inline] lean_int16_to_int8 a = low8 (sign_extend16 a)

let[@inline] lean_int16_to_int32 a = low32 (sign_extend16 a)

let[@inline] lean_int16_to_int64 a = int64_u_of_int (sign_extend16 a)

let[@inline] lean_int16_to_isize a = nativeint_u_of_int (sign_extend16 a)

(* [Int32], represented as [UInt32] *)

let[@inline] lean_int32_add a b = mask32 (Int_u.add a b)

let[@inline] lean_int32_sub a b = mask32 (Int_u.sub a b)

let[@inline] lean_int32_mul a b = mask32 (Int_u.mul a b)

let[@inline] lean_int32_div a b =
  if Int_u.equal b (untag 0)
  then untag 0
  else mask32 (Int_u.unsafe_div (sign_extend32_u a) (sign_extend32_u b))

let[@inline] lean_int32_mod a b =
  if Int_u.equal b (untag 0)
  then a
  else mask32 (Int_u.unsafe_rem (sign_extend32_u a) (sign_extend32_u b))

let[@inline] lean_int32_land a b = mask32 (Int_u.logand a b)

let[@inline] lean_int32_lor a b = mask32 (Int_u.logor a b)

let[@inline] lean_int32_xor a b = mask32 (Int_u.logxor a b)

let[@inline] lean_int32_shift_left a b =
  mask32 (Int_u.shift_left a (shift b 31))

let[@inline] lean_int32_shift_right a b =
  mask32 (Int_u.shift_right (sign_extend32_u a) (shift b 31))

let[@inline] lean_int32_complement a = mask32 (Int_u.logxor a (untag (-1)))

let[@inline] lean_int32_neg a = mask32 (Int_u.sub (untag 0) a)

let[@inline] lean_int32_abs a = low32 (abs (sign_extend32 a))

let[@inline] lean_int32_dec_eq a b = of_bool (Int_u.equal a b)

let[@inline] lean_int32_dec_lt a b =
  of_bool (Int_u.lt (sign_extend32_u a) (sign_extend32_u b))

let[@inline] lean_int32_dec_le a b =
  of_bool (Int_u.le (sign_extend32_u a) (sign_extend32_u b))

let[@inline] lean_int32_to_float a = float_of_int_u (sign_extend32 a)

let[@inline] lean_int32_to_float32 a = float32_of_int_u (sign_extend32 a)

let[@inline] lean_int32_to_int8 a = low8 (sign_extend32 a)

let[@inline] lean_int32_to_int16 a = low16 (sign_extend32 a)

let[@inline] lean_int32_to_int64 a = int64_u_of_int (sign_extend32 a)

let[@inline] lean_int32_to_isize a = nativeint_u_of_int (sign_extend32 a)

(* [Int64], represented as [UInt64] *)

let[@inline] lean_int64_add a b =
  unbox_int64 (Int64.add (box_int64 a) (box_int64 b))

let[@inline] lean_int64_sub a b =
  unbox_int64 (Int64.sub (box_int64 a) (box_int64 b))

let[@inline] lean_int64_mul a b =
  unbox_int64 (Int64.mul (box_int64 a) (box_int64 b))

let[@inline] lean_int64_div a b =
  if Int64_u.equal b (unbox_int64 0L)
  then unbox_int64 0L
  else Int64_u.unsafe_div a b

let[@inline] lean_int64_mod a b =
  if Int64_u.equal b (unbox_int64 0L) then a else Int64_u.unsafe_rem a b

let[@inline] lean_int64_land a b =
  unbox_int64 (Int64.logand (box_int64 a) (box_int64 b))

let[@inline] lean_int64_lor a b =
  unbox_int64 (Int64.logor (box_int64 a) (box_int64 b))

let[@inline] lean_int64_xor a b =
  unbox_int64 (Int64.logxor (box_int64 a) (box_int64 b))

let[@inline] lean_int64_shift_left a b =
  unbox_int64
    (Int64.shift_left (box_int64 a) (Int64.to_int (box_int64 b) land 63))

let[@inline] lean_int64_shift_right a b =
  unbox_int64
    (Int64.shift_right (box_int64 a) (Int64.to_int (box_int64 b) land 63))

let[@inline] lean_int64_complement a = unbox_int64 (Int64.lognot (box_int64 a))

let[@inline] lean_int64_neg a = unbox_int64 (Int64.neg (box_int64 a))

let[@inline] lean_int64_abs a = unbox_int64 (Int64.abs (box_int64 a))

let[@inline] lean_int64_dec_eq a b =
  of_bool (Int64.equal (box_int64 a) (box_int64 b))

let[@inline] lean_int64_dec_lt a b =
  of_bool (Int64.compare (box_int64 a) (box_int64 b) < 0)

let[@inline] lean_int64_dec_le a b =
  of_bool (Int64.compare (box_int64 a) (box_int64 b) <= 0)

let[@inline] lean_int64_to_float a = unbox_float (Int64.to_float (box_int64 a))

let[@inline] lean_int64_to_float32 a = float32_of_int64 (box_int64 a)

let[@inline] lean_int64_to_int8 a = low8 (Int64.to_int (box_int64 a))

let[@inline] lean_int64_to_int16 a = low16 (Int64.to_int (box_int64 a))

let[@inline] lean_int64_to_int32 a = low32 (Int64.to_int (box_int64 a))

let[@inline] lean_int64_to_isize a =
  unbox_nativeint (Int64.to_nativeint (box_int64 a))

(* [ISize], represented as [USize] *)

let[@inline] lean_isize_add a b =
  unbox_nativeint (Nativeint.add (box_nativeint a) (box_nativeint b))

let[@inline] lean_isize_sub a b =
  unbox_nativeint (Nativeint.sub (box_nativeint a) (box_nativeint b))

let[@inline] lean_isize_mul a b =
  unbox_nativeint (Nativeint.mul (box_nativeint a) (box_nativeint b))

let[@inline] lean_isize_div a b =
  if Nativeint_u.equal b (unbox_nativeint 0n)
  then unbox_nativeint 0n
  else Nativeint_u.unsafe_div a b

let[@inline] lean_isize_mod a b =
  if Nativeint_u.equal b (unbox_nativeint 0n)
  then a
  else Nativeint_u.unsafe_rem a b

let[@inline] lean_isize_land a b =
  unbox_nativeint (Nativeint.logand (box_nativeint a) (box_nativeint b))

let[@inline] lean_isize_lor a b =
  unbox_nativeint (Nativeint.logor (box_nativeint a) (box_nativeint b))

let[@inline] lean_isize_xor a b =
  unbox_nativeint (Nativeint.logxor (box_nativeint a) (box_nativeint b))

let[@inline] lean_isize_shift_left a b =
  unbox_nativeint
    (Nativeint.shift_left (box_nativeint a)
       (Nativeint.to_int (box_nativeint b) land 63))

let[@inline] lean_isize_shift_right a b =
  unbox_nativeint
    (Nativeint.shift_right (box_nativeint a)
       (Nativeint.to_int (box_nativeint b) land 63))

let[@inline] lean_isize_complement a =
  unbox_nativeint (Nativeint.lognot (box_nativeint a))

let[@inline] lean_isize_neg a =
  unbox_nativeint (Nativeint.neg (box_nativeint a))

let[@inline] lean_isize_abs a =
  unbox_nativeint (Nativeint.abs (box_nativeint a))

let[@inline] lean_isize_dec_eq a b =
  of_bool (Nativeint.equal (box_nativeint a) (box_nativeint b))

let[@inline] lean_isize_dec_lt a b =
  of_bool (Nativeint.compare (box_nativeint a) (box_nativeint b) < 0)

let[@inline] lean_isize_dec_le a b =
  of_bool (Nativeint.compare (box_nativeint a) (box_nativeint b) <= 0)

let[@inline] lean_isize_to_float a =
  unbox_float (Nativeint.to_float (box_nativeint a))

let[@inline] lean_isize_to_float32 a =
  float32_of_int64 (Int64.of_nativeint (box_nativeint a))

let[@inline] lean_isize_to_int8 a = low8 (Nativeint.to_int (box_nativeint a))

let[@inline] lean_isize_to_int16 a = low16 (Nativeint.to_int (box_nativeint a))

let[@inline] lean_isize_to_int32 a = low32 (Nativeint.to_int (box_nativeint a))

let[@inline] lean_isize_to_int64 a =
  unbox_int64 (Int64.of_nativeint (box_nativeint a))

(* Wide multiplication and division of [UInt64] *)

let mul_hi a b =
  let lo32 x = Int64.logand x 0xffff_ffffL in
  let a0 = lo32 a and a1 = Int64.shift_right_logical a 32 in
  let b0 = lo32 b and b1 = Int64.shift_right_logical b 32 in
  let p01 = Int64.mul a0 b1 and p10 = Int64.mul a1 b0 in
  let mid =
    Int64.add
      (Int64.add (Int64.shift_right_logical (Int64.mul a0 b0) 32) (lo32 p01))
      (lo32 p10)
  in
  Int64.add
    (Int64.add (Int64.mul a1 b1) (Int64.shift_right_logical p01 32))
    (Int64.add
       (Int64.shift_right_logical p10 32)
       (Int64.shift_right_logical mid 32))

(* The quotient and remainder of [hi * 2^64 + lo] divided by [d], which must not
   be zero. The quotient is wrapped to 64 bits. *)
let div_rem_wide hi lo d =
  let hi = ref (Int64.unsigned_rem hi d) and lo = ref lo in
  for _ = 1 to 64 do
    let top = Int64.compare !hi 0L < 0 in
    hi
      := Int64.logor
           (Int64.shift_left !hi 1)
           (Int64.shift_right_logical !lo 63);
    lo := Int64.shift_left !lo 1;
    if top || Int64.unsigned_compare !hi d >= 0
    then begin
      hi := Int64.sub !hi d;
      lo := Int64.logor !lo 1L
    end
  done;
  !lo, !hi

let lean_uint64_mul_hi a b = unbox_int64 (mul_hi (box_int64 a) (box_int64 b))

let lean_uint64_div_wide hi lo d =
  let d = box_int64 d in
  if Int64.equal d 0L
  then unbox_int64 0L
  else unbox_int64 (fst (div_rem_wide (box_int64 hi) (box_int64 lo) d))

let lean_uint64_mul_mod a b m =
  let a = box_int64 a and b = box_int64 b and m = box_int64 m in
  if Int64.equal m 0L
  then unbox_int64 (Int64.mul a b)
  else if Int64.equal m 1L
  then unbox_int64 0L
  else unbox_int64 (snd (div_rem_wide (mul_hi a b) (Int64.mul a b) m))

(* [Bool] *)

let[@inline] lean_bool_to_uint8 (a : lean_bool) = a

let[@inline] lean_bool_to_uint16 (a : lean_bool) = a

let[@inline] lean_bool_to_uint32 (a : lean_bool) = a

let[@inline] lean_bool_to_uint64 a = int64_u_of_int (tag a)

let[@inline] lean_bool_to_usize a = nativeint_u_of_int (tag a)

let[@inline] lean_bool_to_int8 (a : lean_bool) = a

let[@inline] lean_bool_to_int16 (a : lean_bool) = a

let[@inline] lean_bool_to_int32 (a : lean_bool) = a

let[@inline] lean_bool_to_int64 a = int64_u_of_int (tag a)

let[@inline] lean_bool_to_isize a = nativeint_u_of_int (tag a)

let[@inline] lean_strict_and a b = untag (tag a land tag b)

let[@inline] lean_strict_or a b = untag (tag a lor tag b)

let lean_uint64_mix_hash h k =
  unbox_int64 (mix_hash (box_int64 h) (box_int64 k))

let lean_uint32_mix_hash h k = low32 (mix_hash32 (tag h) (tag k))
