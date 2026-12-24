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

(*= OxCaml-Written-By: ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The fixed-width integers, from [UInt8] to [ISize], and [Bool]. This module
    is included in [Lean_runtime], which describes how its functions are called.
*)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** The sum of two [UInt8]s, wrapping around: [UInt8.add]. *)
val lean_uint8_add : int# -> int# -> int#

(** The difference of two [UInt8]s, wrapping around: [UInt8.sub]. *)
val lean_uint8_sub : int# -> int# -> int#

(** The product of two [UInt8]s, wrapping around: [UInt8.mul]. *)
val lean_uint8_mul : int# -> int# -> int#

(** The quotient of two [UInt8]s, rounded down, or zero if the divisor is zero:
    [UInt8.div]. *)
val lean_uint8_div : int# -> int# -> int#

(** The remainder of the division of two [UInt8]s, or the dividend if the
    divisor is zero: [UInt8.mod]. *)
val lean_uint8_mod : int# -> int# -> int#

(** The bitwise and of two [UInt8]s: [UInt8.land]. *)
val lean_uint8_land : int# -> int# -> int#

(** The bitwise or of two [UInt8]s: [UInt8.lor]. *)
val lean_uint8_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [UInt8]s: [UInt8.xor]. *)
val lean_uint8_xor : int# -> int# -> int#

(** The first [UInt8] shifted left by the second modulo 8 bits:
    [UInt8.shiftLeft]. *)
val lean_uint8_shift_left : int# -> int# -> int#

(** The first [UInt8] shifted right by the second modulo 8 bits:
    [UInt8.shiftRight]. *)
val lean_uint8_shift_right : int# -> int# -> int#

(** The bitwise complement of a [UInt8]: [UInt8.complement]. *)
val lean_uint8_complement : int# -> int#

(** The negation of a [UInt8], wrapping around: [UInt8.neg]. *)
val lean_uint8_neg : int# -> int#

(** The position of the highest set bit of a [UInt8], or zero for zero:
    [UInt8.log2]. *)
val lean_uint8_log2 : int# -> int#

(** Whether two [UInt8]s are equal: [UInt8.decEq]. *)
val lean_uint8_dec_eq : int# -> int# -> lean_bool

(** Whether one [UInt8] is less than another: [UInt8.decLt]. *)
val lean_uint8_dec_lt : int# -> int# -> lean_bool

(** Whether one [UInt8] is at most another: [UInt8.decLe]. *)
val lean_uint8_dec_le : int# -> int# -> lean_bool

(** A [UInt8] as the nearest [Float]: [UInt8.toFloat]. *)
val lean_uint8_to_float : int# -> float#

(** A [UInt8] as the nearest [Float32]: [UInt8.toFloat32]. *)
val lean_uint8_to_float32 : int# -> float32_u

(** A [UInt8] as a [UInt16] of the same value: [UInt8.toUInt16]. *)
val lean_uint8_to_uint16 : int# -> int#

(** A [UInt8] as a [UInt32] of the same value: [UInt8.toUInt32]. *)
val lean_uint8_to_uint32 : int# -> int#

(** A [UInt8] as a [UInt64] of the same value: [UInt8.toUInt64]. *)
val lean_uint8_to_uint64 : int# -> int64_u

(** A [UInt8] as a [USize] of the same value: [UInt8.toUSize]. *)
val lean_uint8_to_usize : int# -> nativeint_u

(** The sum of two [UInt16]s, wrapping around: [UInt16.add]. *)
val lean_uint16_add : int# -> int# -> int#

(** The difference of two [UInt16]s, wrapping around: [UInt16.sub]. *)
val lean_uint16_sub : int# -> int# -> int#

(** The product of two [UInt16]s, wrapping around: [UInt16.mul]. *)
val lean_uint16_mul : int# -> int# -> int#

(** The quotient of two [UInt16]s, rounded down, or zero if the divisor is zero:
    [UInt16.div]. *)
val lean_uint16_div : int# -> int# -> int#

(** The remainder of the division of two [UInt16]s, or the dividend if the
    divisor is zero: [UInt16.mod]. *)
val lean_uint16_mod : int# -> int# -> int#

(** The bitwise and of two [UInt16]s: [UInt16.land]. *)
val lean_uint16_land : int# -> int# -> int#

(** The bitwise or of two [UInt16]s: [UInt16.lor]. *)
val lean_uint16_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [UInt16]s: [UInt16.xor]. *)
val lean_uint16_xor : int# -> int# -> int#

(** The first [UInt16] shifted left by the second modulo 16 bits:
    [UInt16.shiftLeft]. *)
val lean_uint16_shift_left : int# -> int# -> int#

(** The first [UInt16] shifted right by the second modulo 16 bits:
    [UInt16.shiftRight]. *)
val lean_uint16_shift_right : int# -> int# -> int#

(** The bitwise complement of a [UInt16]: [UInt16.complement]. *)
val lean_uint16_complement : int# -> int#

(** The negation of a [UInt16], wrapping around: [UInt16.neg]. *)
val lean_uint16_neg : int# -> int#

(** The position of the highest set bit of a [UInt16], or zero for zero:
    [UInt16.log2]. *)
val lean_uint16_log2 : int# -> int#

(** Whether two [UInt16]s are equal: [UInt16.decEq]. *)
val lean_uint16_dec_eq : int# -> int# -> lean_bool

(** Whether one [UInt16] is less than another: [UInt16.decLt]. *)
val lean_uint16_dec_lt : int# -> int# -> lean_bool

(** Whether one [UInt16] is at most another: [UInt16.decLe]. *)
val lean_uint16_dec_le : int# -> int# -> lean_bool

(** A [UInt16] as the nearest [Float]: [UInt16.toFloat]. *)
val lean_uint16_to_float : int# -> float#

(** A [UInt16] as the nearest [Float32]: [UInt16.toFloat32]. *)
val lean_uint16_to_float32 : int# -> float32_u

(** The low 8 bits of a [UInt16], as a [UInt8]: [UInt16.toUInt8]. *)
val lean_uint16_to_uint8 : int# -> int#

(** A [UInt16] as a [UInt32] of the same value: [UInt16.toUInt32]. *)
val lean_uint16_to_uint32 : int# -> int#

(** A [UInt16] as a [UInt64] of the same value: [UInt16.toUInt64]. *)
val lean_uint16_to_uint64 : int# -> int64_u

(** A [UInt16] as a [USize] of the same value: [UInt16.toUSize]. *)
val lean_uint16_to_usize : int# -> nativeint_u

(** The sum of two [UInt32]s, wrapping around: [UInt32.add]. *)
val lean_uint32_add : int# -> int# -> int#

(** The difference of two [UInt32]s, wrapping around: [UInt32.sub]. *)
val lean_uint32_sub : int# -> int# -> int#

(** The product of two [UInt32]s, wrapping around: [UInt32.mul]. *)
val lean_uint32_mul : int# -> int# -> int#

(** The quotient of two [UInt32]s, rounded down, or zero if the divisor is zero:
    [UInt32.div]. *)
val lean_uint32_div : int# -> int# -> int#

(** The remainder of the division of two [UInt32]s, or the dividend if the
    divisor is zero: [UInt32.mod]. *)
val lean_uint32_mod : int# -> int# -> int#

(** The bitwise and of two [UInt32]s: [UInt32.land]. *)
val lean_uint32_land : int# -> int# -> int#

(** The bitwise or of two [UInt32]s: [UInt32.lor]. *)
val lean_uint32_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [UInt32]s: [UInt32.xor]. *)
val lean_uint32_xor : int# -> int# -> int#

(** The first [UInt32] shifted left by the second modulo 32 bits:
    [UInt32.shiftLeft]. *)
val lean_uint32_shift_left : int# -> int# -> int#

(** The first [UInt32] shifted right by the second modulo 32 bits:
    [UInt32.shiftRight]. *)
val lean_uint32_shift_right : int# -> int# -> int#

(** The bitwise complement of a [UInt32]: [UInt32.complement]. *)
val lean_uint32_complement : int# -> int#

(** The negation of a [UInt32], wrapping around: [UInt32.neg]. *)
val lean_uint32_neg : int# -> int#

(** The position of the highest set bit of a [UInt32], or zero for zero:
    [UInt32.log2]. *)
val lean_uint32_log2 : int# -> int#

(** Whether two [UInt32]s are equal: [UInt32.decEq]. *)
val lean_uint32_dec_eq : int# -> int# -> lean_bool

(** Whether one [UInt32] is less than another: [UInt32.decLt]. *)
val lean_uint32_dec_lt : int# -> int# -> lean_bool

(** Whether one [UInt32] is at most another: [UInt32.decLe]. *)
val lean_uint32_dec_le : int# -> int# -> lean_bool

(** A [UInt32] as the nearest [Float]: [UInt32.toFloat]. *)
val lean_uint32_to_float : int# -> float#

(** A [UInt32] as the nearest [Float32]: [UInt32.toFloat32]. *)
val lean_uint32_to_float32 : int# -> float32_u

(** The low 8 bits of a [UInt32], as a [UInt8]: [UInt32.toUInt8]. *)
val lean_uint32_to_uint8 : int# -> int#

(** The low 16 bits of a [UInt32], as a [UInt16]: [UInt32.toUInt16]. *)
val lean_uint32_to_uint16 : int# -> int#

(** A [UInt32] as a [UInt64] of the same value: [UInt32.toUInt64]. *)
val lean_uint32_to_uint64 : int# -> int64_u

(** A [UInt32] as a [USize] of the same value: [UInt32.toUSize]. *)
val lean_uint32_to_usize : int# -> nativeint_u

(** The sum of two [UInt64]s, wrapping around: [UInt64.add]. *)
val lean_uint64_add : int64_u -> int64_u -> int64_u

(** The difference of two [UInt64]s, wrapping around: [UInt64.sub]. *)
val lean_uint64_sub : int64_u -> int64_u -> int64_u

(** The product of two [UInt64]s, wrapping around: [UInt64.mul]. *)
val lean_uint64_mul : int64_u -> int64_u -> int64_u

(** The quotient of two [UInt64]s, rounded down, or zero if the divisor is zero:
    [UInt64.div]. *)
val lean_uint64_div : int64_u -> int64_u -> int64_u

(** The remainder of the division of two [UInt64]s, or the dividend if the
    divisor is zero: [UInt64.mod]. *)
val lean_uint64_mod : int64_u -> int64_u -> int64_u

(** The bitwise and of two [UInt64]s: [UInt64.land]. *)
val lean_uint64_land : int64_u -> int64_u -> int64_u

(** The bitwise or of two [UInt64]s: [UInt64.lor]. *)
val lean_uint64_lor : int64_u -> int64_u -> int64_u

(** The bitwise exclusive or of two [UInt64]s: [UInt64.xor]. *)
val lean_uint64_xor : int64_u -> int64_u -> int64_u

(** The first [UInt64] shifted left by the second modulo 64 bits:
    [UInt64.shiftLeft]. *)
val lean_uint64_shift_left : int64_u -> int64_u -> int64_u

(** The first [UInt64] shifted right by the second modulo 64 bits:
    [UInt64.shiftRight]. *)
val lean_uint64_shift_right : int64_u -> int64_u -> int64_u

(** The bitwise complement of a [UInt64]: [UInt64.complement]. *)
val lean_uint64_complement : int64_u -> int64_u

(** The negation of a [UInt64], wrapping around: [UInt64.neg]. *)
val lean_uint64_neg : int64_u -> int64_u

(** The position of the highest set bit of a [UInt64], or zero for zero:
    [UInt64.log2]. *)
val lean_uint64_log2 : int64_u -> int64_u

(** Whether two [UInt64]s are equal: [UInt64.decEq]. *)
val lean_uint64_dec_eq : int64_u -> int64_u -> lean_bool

(** Whether one [UInt64] is less than another: [UInt64.decLt]. *)
val lean_uint64_dec_lt : int64_u -> int64_u -> lean_bool

(** Whether one [UInt64] is at most another: [UInt64.decLe]. *)
val lean_uint64_dec_le : int64_u -> int64_u -> lean_bool

(** A [UInt64] as the nearest [Float]: [UInt64.toFloat]. *)
val lean_uint64_to_float : int64_u -> float#

(** A [UInt64] as the nearest [Float32]: [UInt64.toFloat32]. *)
val lean_uint64_to_float32 : int64_u -> float32_u

(** The low 8 bits of a [UInt64], as a [UInt8]: [UInt64.toUInt8]. *)
val lean_uint64_to_uint8 : int64_u -> int#

(** The low 16 bits of a [UInt64], as a [UInt16]: [UInt64.toUInt16]. *)
val lean_uint64_to_uint16 : int64_u -> int#

(** The low 32 bits of a [UInt64], as a [UInt32]: [UInt64.toUInt32]. *)
val lean_uint64_to_uint32 : int64_u -> int#

(** A [UInt64] as a [USize] of the same value: [UInt64.toUSize]. *)
val lean_uint64_to_usize : int64_u -> nativeint_u

(** The sum of two [USize]s, wrapping around: [USize.add]. *)
val lean_usize_add : nativeint_u -> nativeint_u -> nativeint_u

(** The difference of two [USize]s, wrapping around: [USize.sub]. *)
val lean_usize_sub : nativeint_u -> nativeint_u -> nativeint_u

(** The product of two [USize]s, wrapping around: [USize.mul]. *)
val lean_usize_mul : nativeint_u -> nativeint_u -> nativeint_u

(** The quotient of two [USize]s, rounded down, or zero if the divisor is zero:
    [USize.div]. *)
val lean_usize_div : nativeint_u -> nativeint_u -> nativeint_u

(** The remainder of the division of two [USize]s, or the dividend if the
    divisor is zero: [USize.mod]. *)
val lean_usize_mod : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise and of two [USize]s: [USize.land]. *)
val lean_usize_land : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise or of two [USize]s: [USize.lor]. *)
val lean_usize_lor : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise exclusive or of two [USize]s: [USize.xor]. *)
val lean_usize_xor : nativeint_u -> nativeint_u -> nativeint_u

(** The first [USize] shifted left by the second modulo 64 bits:
    [USize.shiftLeft]. *)
val lean_usize_shift_left : nativeint_u -> nativeint_u -> nativeint_u

(** The first [USize] shifted right by the second modulo 64 bits:
    [USize.shiftRight]. *)
val lean_usize_shift_right : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise complement of a [USize]: [USize.complement]. *)
val lean_usize_complement : nativeint_u -> nativeint_u

(** The negation of a [USize], wrapping around: [USize.neg]. *)
val lean_usize_neg : nativeint_u -> nativeint_u

(** The position of the highest set bit of a [USize], or zero for zero:
    [USize.log2]. *)
val lean_usize_log2 : nativeint_u -> nativeint_u

(** Whether two [USize]s are equal: [USize.decEq]. *)
val lean_usize_dec_eq : nativeint_u -> nativeint_u -> lean_bool

(** Whether one [USize] is less than another: [USize.decLt]. *)
val lean_usize_dec_lt : nativeint_u -> nativeint_u -> lean_bool

(** Whether one [USize] is at most another: [USize.decLe]. *)
val lean_usize_dec_le : nativeint_u -> nativeint_u -> lean_bool

(** A [USize] as the nearest [Float]: [USize.toFloat]. *)
val lean_usize_to_float : nativeint_u -> float#

(** A [USize] as the nearest [Float32]: [USize.toFloat32]. *)
val lean_usize_to_float32 : nativeint_u -> float32_u

(** The low 8 bits of a [USize], as a [UInt8]: [USize.toUInt8]. *)
val lean_usize_to_uint8 : nativeint_u -> int#

(** The low 16 bits of a [USize], as a [UInt16]: [USize.toUInt16]. *)
val lean_usize_to_uint16 : nativeint_u -> int#

(** The low 32 bits of a [USize], as a [UInt32]: [USize.toUInt32]. *)
val lean_usize_to_uint32 : nativeint_u -> int#

(** A [USize] as a [UInt64] of the same value: [USize.toUInt64]. *)
val lean_usize_to_uint64 : nativeint_u -> int64_u

(** The sum of two [Int8]s, wrapping around: [Int8.add]. *)
val lean_int8_add : int# -> int# -> int#

(** The difference of two [Int8]s, wrapping around: [Int8.sub]. *)
val lean_int8_sub : int# -> int# -> int#

(** The product of two [Int8]s, wrapping around: [Int8.mul]. *)
val lean_int8_mul : int# -> int# -> int#

(** The quotient of two [Int8]s, rounded towards zero and wrapping around, or
    zero if the divisor is zero: [Int8.div]. *)
val lean_int8_div : int# -> int# -> int#

(** The remainder of the truncated division of two [Int8]s, or the dividend if
    the divisor is zero: [Int8.mod]. The result has the sign of the dividend. *)
val lean_int8_mod : int# -> int# -> int#

(** The bitwise and of two [Int8]s: [Int8.land]. *)
val lean_int8_land : int# -> int# -> int#

(** The bitwise or of two [Int8]s: [Int8.lor]. *)
val lean_int8_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [Int8]s: [Int8.xor]. *)
val lean_int8_xor : int# -> int# -> int#

(** The first [Int8] shifted left by the second, modulo 8 bits:
    [Int8.shiftLeft]. *)
val lean_int8_shift_left : int# -> int# -> int#

(** The first [Int8] shifted right arithmetically by the second modulo 8 bits:
    [Int8.shiftRight]. *)
val lean_int8_shift_right : int# -> int# -> int#

(** The bitwise complement of an [Int8]: [Int8.complement]. *)
val lean_int8_complement : int# -> int#

(** The negation of an [Int8], wrapping around: [Int8.neg]. *)
val lean_int8_neg : int# -> int#

(** The absolute value of an [Int8], where the absolute value of the least
    [Int8] wraps around to itself: [Int8.abs]. *)
val lean_int8_abs : int# -> int#

(** Whether two [Int8]s are equal: [Int8.decEq]. *)
val lean_int8_dec_eq : int# -> int# -> lean_bool

(** Whether one [Int8] is less than another: [Int8.decLt]. *)
val lean_int8_dec_lt : int# -> int# -> lean_bool

(** Whether one [Int8] is at most another: [Int8.decLe]. *)
val lean_int8_dec_le : int# -> int# -> lean_bool

(** An [Int8] as the nearest [Float]: [Int8.toFloat]. *)
val lean_int8_to_float : int# -> float#

(** An [Int8] as the nearest [Float32]: [Int8.toFloat32]. *)
val lean_int8_to_float32 : int# -> float32_u

(** An [Int8] as an [Int16] of the same value: [Int8.toInt16]. *)
val lean_int8_to_int16 : int# -> int#

(** An [Int8] as an [Int32] of the same value: [Int8.toInt32]. *)
val lean_int8_to_int32 : int# -> int#

(** An [Int8] as an [Int64] of the same value: [Int8.toInt64]. *)
val lean_int8_to_int64 : int# -> int64_u

(** An [Int8] as an [ISize] of the same value: [Int8.toISize]. *)
val lean_int8_to_isize : int# -> nativeint_u

(** The sum of two [Int16]s, wrapping around: [Int16.add]. *)
val lean_int16_add : int# -> int# -> int#

(** The difference of two [Int16]s, wrapping around: [Int16.sub]. *)
val lean_int16_sub : int# -> int# -> int#

(** The product of two [Int16]s, wrapping around: [Int16.mul]. *)
val lean_int16_mul : int# -> int# -> int#

(** The quotient of two [Int16]s, rounded towards zero and wrapping around, or
    zero if the divisor is zero: [Int16.div]. *)
val lean_int16_div : int# -> int# -> int#

(** The remainder of the truncated division of two [Int16]s, or the dividend if
    the divisor is zero: [Int16.mod]. The remainder has the sign of the
    dividend. *)
val lean_int16_mod : int# -> int# -> int#

(** The bitwise and of two [Int16]s: [Int16.land]. *)
val lean_int16_land : int# -> int# -> int#

(** The bitwise or of two [Int16]s: [Int16.lor]. *)
val lean_int16_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [Int16]s: [Int16.xor]. *)
val lean_int16_xor : int# -> int# -> int#

(** The first [Int16] shifted left by the second modulo 16 bits:
    [Int16.shiftLeft]. *)
val lean_int16_shift_left : int# -> int# -> int#

(** The first [Int16] shifted right arithmetically by the second modulo 16 bits:
    [Int16.shiftRight]. *)
val lean_int16_shift_right : int# -> int# -> int#

(** The bitwise complement of an [Int16]: [Int16.complement]. *)
val lean_int16_complement : int# -> int#

(** The negation of an [Int16], wrapping around: [Int16.neg]. *)
val lean_int16_neg : int# -> int#

(** The absolute value of an [Int16], where the absolute value of the least
    [Int16] wraps around to itself: [Int16.abs]. *)
val lean_int16_abs : int# -> int#

(** Whether two [Int16]s are equal: [Int16.decEq]. *)
val lean_int16_dec_eq : int# -> int# -> lean_bool

(** Whether one [Int16] is less than another: [Int16.decLt]. *)
val lean_int16_dec_lt : int# -> int# -> lean_bool

(** Whether one [Int16] is at most another: [Int16.decLe]. *)
val lean_int16_dec_le : int# -> int# -> lean_bool

(** An [Int16] as the nearest [Float]: [Int16.toFloat]. *)
val lean_int16_to_float : int# -> float#

(** An [Int16] as the nearest [Float32]: [Int16.toFloat32]. *)
val lean_int16_to_float32 : int# -> float32_u

(** The low 8 bits of an [Int16], as an [Int8]: [Int16.toInt8]. *)
val lean_int16_to_int8 : int# -> int#

(** An [Int16] as an [Int32] of the same value: [Int16.toInt32]. *)
val lean_int16_to_int32 : int# -> int#

(** An [Int16] as an [Int64] of the same value: [Int16.toInt64]. *)
val lean_int16_to_int64 : int# -> int64_u

(** An [Int16] as an [ISize] of the same value: [Int16.toISize]. *)
val lean_int16_to_isize : int# -> nativeint_u

(** The sum of two [Int32]s, wrapping around: [Int32.add]. *)
val lean_int32_add : int# -> int# -> int#

(** The difference of two [Int32]s, wrapping around: [Int32.sub]. *)
val lean_int32_sub : int# -> int# -> int#

(** The product of two [Int32]s, wrapping around: [Int32.mul]. *)
val lean_int32_mul : int# -> int# -> int#

(** The quotient of two [Int32]s, rounded towards zero and wrapping around, or
    zero if the divisor is zero: [Int32.div]. *)
val lean_int32_div : int# -> int# -> int#

(** The remainder of the truncated division of two [Int32]s, or the dividend if
    the divisor is zero: [Int32.mod]. The remainder has the sign of the
    dividend. *)
val lean_int32_mod : int# -> int# -> int#

(** The bitwise and of two [Int32]s: [Int32.land]. *)
val lean_int32_land : int# -> int# -> int#

(** The bitwise or of two [Int32]s: [Int32.lor]. *)
val lean_int32_lor : int# -> int# -> int#

(** The bitwise exclusive or of two [Int32]s: [Int32.xor]. *)
val lean_int32_xor : int# -> int# -> int#

(** The first [Int32] shifted left by the second modulo 32 bits:
    [Int32.shiftLeft]. *)
val lean_int32_shift_left : int# -> int# -> int#

(** The first [Int32] shifted right arithmetically by the second modulo 32 bits:
    [Int32.shiftRight]. *)
val lean_int32_shift_right : int# -> int# -> int#

(** The bitwise complement of an [Int32]: [Int32.complement]. *)
val lean_int32_complement : int# -> int#

(** The negation of an [Int32], wrapping around: [Int32.neg]. *)
val lean_int32_neg : int# -> int#

(** The absolute value of an [Int32], where the absolute value of the least
    [Int32] wraps around to itself: [Int32.abs]. *)
val lean_int32_abs : int# -> int#

(** Whether two [Int32]s are equal: [Int32.decEq]. *)
val lean_int32_dec_eq : int# -> int# -> lean_bool

(** Whether one [Int32] is less than another: [Int32.decLt]. *)
val lean_int32_dec_lt : int# -> int# -> lean_bool

(** Whether one [Int32] is at most another: [Int32.decLe]. *)
val lean_int32_dec_le : int# -> int# -> lean_bool

(** An [Int32] as the nearest [Float]: [Int32.toFloat]. *)
val lean_int32_to_float : int# -> float#

(** An [Int32] as the nearest [Float32]: [Int32.toFloat32]. *)
val lean_int32_to_float32 : int# -> float32_u

(** The low 8 bits of an [Int32], as an [Int8]: [Int32.toInt8]. *)
val lean_int32_to_int8 : int# -> int#

(** The low 16 bits of an [Int32], as an [Int16]: [Int32.toInt16]. *)
val lean_int32_to_int16 : int# -> int#

(** An [Int32] as an [Int64] of the same value: [Int32.toInt64]. *)
val lean_int32_to_int64 : int# -> int64_u

(** An [Int32] as an [ISize] of the same value: [Int32.toISize]. *)
val lean_int32_to_isize : int# -> nativeint_u

(** The sum of two [Int64]s, wrapping around: [Int64.add]. *)
val lean_int64_add : int64_u -> int64_u -> int64_u

(** The difference of two [Int64]s, wrapping around: [Int64.sub]. *)
val lean_int64_sub : int64_u -> int64_u -> int64_u

(** The product of two [Int64]s, wrapping around: [Int64.mul]. *)
val lean_int64_mul : int64_u -> int64_u -> int64_u

(** The quotient of two [Int64]s, rounded towards zero and wrapping around, or
    zero if the divisor is zero: [Int64.div]. *)
val lean_int64_div : int64_u -> int64_u -> int64_u

(** The remainder of the truncated division of two [Int64]s, or the dividend if
    the divisor is zero: [Int64.mod]. The remainder has the sign of the
    dividend. *)
val lean_int64_mod : int64_u -> int64_u -> int64_u

(** The bitwise and of two [Int64]s: [Int64.land]. *)
val lean_int64_land : int64_u -> int64_u -> int64_u

(** The bitwise or of two [Int64]s: [Int64.lor]. *)
val lean_int64_lor : int64_u -> int64_u -> int64_u

(** The bitwise exclusive or of two [Int64]s: [Int64.xor]. *)
val lean_int64_xor : int64_u -> int64_u -> int64_u

(** The first [Int64] shifted left by the second modulo 64 bits:
    [Int64.shiftLeft]. *)
val lean_int64_shift_left : int64_u -> int64_u -> int64_u

(** The first [Int64] shifted right arithmetically by the second modulo 64 bits:
    [Int64.shiftRight]. *)
val lean_int64_shift_right : int64_u -> int64_u -> int64_u

(** The bitwise complement of an [Int64]: [Int64.complement]. *)
val lean_int64_complement : int64_u -> int64_u

(** The negation of an [Int64], wrapping around: [Int64.neg]. *)
val lean_int64_neg : int64_u -> int64_u

(** The absolute value of an [Int64], where the absolute value of the least
    [Int64] wraps around to itself: [Int64.abs]. *)
val lean_int64_abs : int64_u -> int64_u

(** Whether two [Int64]s are equal: [Int64.decEq]. *)
val lean_int64_dec_eq : int64_u -> int64_u -> lean_bool

(** Whether one [Int64] is less than another: [Int64.decLt]. *)
val lean_int64_dec_lt : int64_u -> int64_u -> lean_bool

(** Whether one [Int64] is at most another: [Int64.decLe]. *)
val lean_int64_dec_le : int64_u -> int64_u -> lean_bool

(** An [Int64] as the nearest [Float]: [Int64.toFloat]. *)
val lean_int64_to_float : int64_u -> float#

(** An [Int64] as the nearest [Float32]: [Int64.toFloat32]. *)
val lean_int64_to_float32 : int64_u -> float32_u

(** The low 8 bits of an [Int64], as an [Int8]: [Int64.toInt8]. *)
val lean_int64_to_int8 : int64_u -> int#

(** The low 16 bits of an [Int64], as an [Int16]: [Int64.toInt16]. *)
val lean_int64_to_int16 : int64_u -> int#

(** The low 32 bits of an [Int64], as an [Int32]: [Int64.toInt32]. *)
val lean_int64_to_int32 : int64_u -> int#

(** An [Int64] as an [ISize] of the same value: [Int64.toISize]. *)
val lean_int64_to_isize : int64_u -> nativeint_u

(** The sum of two [ISize]s, wrapping around: [ISize.add]. *)
val lean_isize_add : nativeint_u -> nativeint_u -> nativeint_u

(** The difference of two [ISize]s, wrapping around: [ISize.sub]. *)
val lean_isize_sub : nativeint_u -> nativeint_u -> nativeint_u

(** The product of two [ISize]s, wrapping around: [ISize.mul]. *)
val lean_isize_mul : nativeint_u -> nativeint_u -> nativeint_u

(** The quotient of two [ISize]s, rounded towards zero and wrapping around, or
    zero if the divisor is zero: [ISize.div]. *)
val lean_isize_div : nativeint_u -> nativeint_u -> nativeint_u

(** The remainder of the truncated division of two [ISize]s, or the dividend if
    the divisor is zero: [ISize.mod]. The remainder has the sign of the
    dividend. *)
val lean_isize_mod : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise and of two [ISize]s: [ISize.land]. *)
val lean_isize_land : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise or of two [ISize]s: [ISize.lor]. *)
val lean_isize_lor : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise exclusive or of two [ISize]s: [ISize.xor]. *)
val lean_isize_xor : nativeint_u -> nativeint_u -> nativeint_u

(** The first [ISize] shifted left by the second modulo 64 bits:
    [ISize.shiftLeft]. *)
val lean_isize_shift_left : nativeint_u -> nativeint_u -> nativeint_u

(** The first [ISize] shifted right arithmetically by the second modulo 64 bits:
    [ISize.shiftRight]. *)
val lean_isize_shift_right : nativeint_u -> nativeint_u -> nativeint_u

(** The bitwise complement of an [ISize]: [ISize.complement]. *)
val lean_isize_complement : nativeint_u -> nativeint_u

(** The negation of an [ISize], wrapping around: [ISize.neg]. *)
val lean_isize_neg : nativeint_u -> nativeint_u

(** The absolute value of an [ISize], where the absolute value of the least
    [ISize] wraps around to itself: [ISize.abs]. *)
val lean_isize_abs : nativeint_u -> nativeint_u

(** Whether two [ISize]s are equal: [ISize.decEq]. *)
val lean_isize_dec_eq : nativeint_u -> nativeint_u -> lean_bool

(** Whether one [ISize] is less than another: [ISize.decLt]. *)
val lean_isize_dec_lt : nativeint_u -> nativeint_u -> lean_bool

(** Whether one [ISize] is at most another: [ISize.decLe]. *)
val lean_isize_dec_le : nativeint_u -> nativeint_u -> lean_bool

(** An [ISize] as the nearest [Float]: [ISize.toFloat]. *)
val lean_isize_to_float : nativeint_u -> float#

(** An [ISize] as the nearest [Float32]: [ISize.toFloat32]. *)
val lean_isize_to_float32 : nativeint_u -> float32_u

(** The low 8 bits of an [ISize], as an [Int8]: [ISize.toInt8]. *)
val lean_isize_to_int8 : nativeint_u -> int#

(** The low 16 bits of an [ISize], as an [Int16]: [ISize.toInt16]. *)
val lean_isize_to_int16 : nativeint_u -> int#

(** The low 32 bits of an [ISize], as an [Int32]: [ISize.toInt32]. *)
val lean_isize_to_int32 : nativeint_u -> int#

(** An [ISize] as an [Int64] of the same value: [ISize.toInt64]. *)
val lean_isize_to_int64 : nativeint_u -> int64_u

(** The high 64 bits of the product of two [UInt64]s: [UInt64.mulHi]. *)
val lean_uint64_mul_hi : int64_u -> int64_u -> int64_u

(** [lean_uint64_div_wide hi lo d] is the quotient of [hi * 2^64 + lo] by [d],
    wrapped to 64 bits, or zero if [d] is zero: [UInt64.divWide]. *)
val lean_uint64_div_wide : int64_u -> int64_u -> int64_u -> int64_u

(** The product of the first two [UInt64]s modulo the third, or the product
    wrapped to 64 bits if the modulus is zero: [UInt64.mulMod]. *)
val lean_uint64_mul_mod : int64_u -> int64_u -> int64_u -> int64_u

(** [true] as 1 and [false] as 0, as a [UInt8]: [Bool.toUInt8]. *)
val lean_bool_to_uint8 : lean_bool -> int#

(** [true] as 1 and [false] as 0, as a [UInt16]: [Bool.toUInt16]. *)
val lean_bool_to_uint16 : lean_bool -> int#

(** [true] as 1 and [false] as 0, as a [UInt32]: [Bool.toUInt32]. *)
val lean_bool_to_uint32 : lean_bool -> int#

(** [true] as 1 and [false] as 0, as a [UInt64]: [Bool.toUInt64]. *)
val lean_bool_to_uint64 : lean_bool -> int64_u

(** [true] as 1 and [false] as 0, as a [USize]: [Bool.toUSize]. *)
val lean_bool_to_usize : lean_bool -> nativeint_u

(** [true] as 1 and [false] as 0, as an [Int8]: [Bool.toInt8]. *)
val lean_bool_to_int8 : lean_bool -> int#

(** [true] as 1 and [false] as 0, as an [Int16]: [Bool.toInt16]. *)
val lean_bool_to_int16 : lean_bool -> int#

(** [true] as 1 and [false] as 0, as an [Int32]: [Bool.toInt32]. *)
val lean_bool_to_int32 : lean_bool -> int#

(** [true] as 1 and [false] as 0, as an [Int64]: [Bool.toInt64]. *)
val lean_bool_to_int64 : lean_bool -> int64_u

(** [true] as 1 and [false] as 0, as an [ISize]: [Bool.toISize]. *)
val lean_bool_to_isize : lean_bool -> nativeint_u

(** The conjunction of two [Bool]s, both evaluated: [strictAnd]. *)
val lean_strict_and : lean_bool -> lean_bool -> lean_bool

(** The disjunction of two [Bool]s, both evaluated: [strictOr]. *)
val lean_strict_or : lean_bool -> lean_bool -> lean_bool

(** Two 64-bit hashes mixed into one: [mixHash]. *)
val lean_uint64_mix_hash : int64_u -> int64_u -> int64_u

(** Two 32-bit hashes mixed into one: [mixHash32]. *)
val lean_uint32_mix_hash : int# -> int# -> int#
