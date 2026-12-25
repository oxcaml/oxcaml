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

(** [Float], [Float32] and the functions of C's mathematical library. This
    module is included in [Lean_runtime], which describes how its functions are
    called. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** A Lean [Int]: see [Lean_nat.lean_int]. *)
type lean_int := Lean_nat.lean_int

(** The sum of two [Float]s: [Float.add]. *)
val lean_float_add : float# -> float# -> float#

(** The difference of two [Float]s: [Float.sub]. *)
val lean_float_sub : float# -> float# -> float#

(** The product of two [Float]s: [Float.mul]. *)
val lean_float_mul : float# -> float# -> float#

(** The quotient of two [Float]s: [Float.div]. *)
val lean_float_div : float# -> float# -> float#

(** The negation of a [Float]: [Float.neg]. *)
val lean_float_negate : float# -> float#

(** Whether two [Float]s are equal, where a NaN is equal to nothing:
    [Float.beq]. *)
val lean_float_beq : float# -> float# -> lean_bool

(** Whether one [Float] is less than another: [Float.decLt]. *)
val lean_float_decLt : float# -> float# -> lean_bool

(** Whether one [Float] is at most another: [Float.decLe]. *)
val lean_float_decLe : float# -> float# -> lean_bool

(** Whether a [Float] is a NaN: [Float.isNaN]. *)
val lean_float_isnan : float# -> lean_bool

(** Whether a [Float] is neither infinite nor a NaN: [Float.isFinite]. *)
val lean_float_isfinite : float# -> lean_bool

(** Whether a [Float] is infinite: [Float.isInf]. *)
val lean_float_isinf : float# -> lean_bool

(** A [Float] rounded to the nearest [Float32]: [Float.toFloat32]. *)
val lean_float_to_float32 : float# -> float32_u

(** A [Float32] as a [Float], exactly: [Float32.toFloat]. *)
val lean_float32_to_float : float32_u -> float#

(** A [Float] as a [UInt8], rounded towards zero and saturating, or zero for a
    NaN: [Float.toUInt8]. *)
val lean_float_to_uint8 : float# -> int#

(** A [Float] as a [UInt16], rounded towards zero and saturating, or zero for a
    NaN: [Float.toUInt16]. *)
val lean_float_to_uint16 : float# -> int#

(** A [Float] as a [UInt32], rounded towards zero and saturating, or zero for a
    NaN: [Float.toUInt32]. *)
val lean_float_to_uint32 : float# -> int#

(** A [Float] as a [UInt64], rounded towards zero and saturating, or zero for a
    NaN: [Float.toUInt64]. *)
val lean_float_to_uint64 : float# -> int64_u

(** A [Float] as a [USize], rounded towards zero and saturating, or zero for a
    NaN: [Float.toUSize]. *)
val lean_float_to_usize : float# -> nativeint_u

(** A [Float] as an [Int8], rounded towards zero and saturating, or zero for a
    NaN: [Float.toInt8]. *)
val lean_float_to_int8 : float# -> int#

(** A [Float] as an [Int16], rounded towards zero and saturating, or zero for a
    NaN: [Float.toInt16]. *)
val lean_float_to_int16 : float# -> int#

(** A [Float] as an [Int32], rounded towards zero and saturating, or zero for a
    NaN: [Float.toInt32]. *)
val lean_float_to_int32 : float# -> int#

(** A [Float] as an [Int64], rounded towards zero and saturating, or zero for a
    NaN: [Float.toInt64]. *)
val lean_float_to_int64 : float# -> int64_u

(** A [Float] as an [ISize], rounded towards zero and saturating, or zero for a
    NaN: [Float.toISize]. *)
val lean_float_to_isize : float# -> nativeint_u

(** A [Float] in decimal with six digits after the point, or [NaN]:
    [Float.toString]. *)
val lean_float_to_string : float# -> string

(** The [Float] with the given bits, with any NaN replaced by the canonical
    quiet NaN: [Float.ofBits]. *)
val lean_float_of_bits : int64_u -> float#

(** The bits of a [Float], with the canonical quiet NaN for every NaN:
    [Float.toBits]. *)
val lean_float_to_bits : float# -> int64_u

(** A [Float] times two to the power of an integer, rounded once:
    [Float.scaleB]. Unlike Lean's implementation, an exponent that does not fit
    in 32 bits preserves NaNs, infinities and the sign of zero. *)
val lean_float_scaleb : float# -> lean_int -> float#

(** The mantissa and exponent of a [Float], with exponent zero for a NaN or an
    infinity: [Float.frExp]. *)
val lean_float_frexp : float# -> float * lean_int

(** The lesser of two [Float]s, or a NaN if either is a NaN, with [-0.] less
    than [0.]: [Float.minimum]. *)
val lean_float_minimum : float# -> float# -> float#

(** The greater of two [Float]s, or a NaN if either is a NaN, with [0.] greater
    than [-0.]: [Float.maximum]. *)
val lean_float_maximum : float# -> float# -> float#

(** As [lean_float_minimum], except that a number is preferred to a NaN:
    [Float.minimumNumber]. *)
val lean_float_minimum_number : float# -> float# -> float#

(** As [lean_float_maximum], except that a number is preferred to a NaN:
    [Float.maximumNumber]. *)
val lean_float_maximum_number : float# -> float# -> float#

(** The sum of two [Float32]s: [Float32.add]. *)
val lean_float32_add : float32_u -> float32_u -> float32_u

(** The difference of two [Float32]s: [Float32.sub]. *)
val lean_float32_sub : float32_u -> float32_u -> float32_u

(** The product of two [Float32]s: [Float32.mul]. *)
val lean_float32_mul : float32_u -> float32_u -> float32_u

(** The quotient of two [Float32]s: [Float32.div]. *)
val lean_float32_div : float32_u -> float32_u -> float32_u

(** The negation of a [Float32]: [Float32.neg]. *)
val lean_float32_negate : float32_u -> float32_u

(** Whether two [Float32]s are equal, where a NaN is equal to nothing:
    [Float32.beq]. *)
val lean_float32_beq : float32_u -> float32_u -> lean_bool

(** Whether one [Float32] is less than another: [Float32.decLt]. *)
val lean_float32_decLt : float32_u -> float32_u -> lean_bool

(** Whether one [Float32] is at most another: [Float32.decLe]. *)
val lean_float32_decLe : float32_u -> float32_u -> lean_bool

(** Whether a [Float32] is a NaN: [Float32.isNaN]. *)
val lean_float32_isnan : float32_u -> lean_bool

(** Whether a [Float32] is neither infinite nor a NaN: [Float32.isFinite]. *)
val lean_float32_isfinite : float32_u -> lean_bool

(** Whether a [Float32] is infinite: [Float32.isInf]. *)
val lean_float32_isinf : float32_u -> lean_bool

(** A [Float32] as a [UInt8], rounded towards zero and saturating, or zero for a
    NaN: [Float32.toUInt8]. *)
val lean_float32_to_uint8 : float32_u -> int#

(** A [Float32] as a [UInt16], rounded towards zero and saturating, or zero for
    a NaN: [Float32.toUInt16]. *)
val lean_float32_to_uint16 : float32_u -> int#

(** A [Float32] as a [UInt32], rounded towards zero and saturating, or zero for
    a NaN: [Float32.toUInt32]. *)
val lean_float32_to_uint32 : float32_u -> int#

(** A [Float32] as a [UInt64], rounded towards zero and saturating, or zero for
    a NaN: [Float32.toUInt64]. *)
val lean_float32_to_uint64 : float32_u -> int64_u

(** A [Float32] as a [USize], rounded towards zero and saturating, or zero for a
    NaN: [Float32.toUSize]. *)
val lean_float32_to_usize : float32_u -> nativeint_u

(** A [Float32] as an [Int8], rounded towards zero and saturating, or zero for a
    NaN: [Float32.toInt8]. *)
val lean_float32_to_int8 : float32_u -> int#

(** A [Float32] as an [Int16], rounded towards zero and saturating, or zero for
    a NaN: [Float32.toInt16]. *)
val lean_float32_to_int16 : float32_u -> int#

(** A [Float32] as an [Int32], rounded towards zero and saturating, or zero for
    a NaN: [Float32.toInt32]. *)
val lean_float32_to_int32 : float32_u -> int#

(** A [Float32] as an [Int64], rounded towards zero and saturating, or zero for
    a NaN: [Float32.toInt64]. *)
val lean_float32_to_int64 : float32_u -> int64_u

(** A [Float32] as an [ISize], rounded towards zero and saturating, or zero for
    a NaN: [Float32.toISize]. *)
val lean_float32_to_isize : float32_u -> nativeint_u

(** A [Float32] in decimal with six digits after the point, or [NaN]:
    [Float32.toString]. *)
val lean_float32_to_string : float32_u -> string

(** The [Float32] with the given bits, with any NaN replaced by the canonical
    quiet NaN: [Float32.ofBits]. *)
val lean_float32_of_bits : int# -> float32_u

(** The bits of a [Float32], with the canonical quiet NaN for every NaN:
    [Float32.toBits]. *)
val lean_float32_to_bits : float32_u -> int#

(** A [Float32] times two to the power of an integer, rounded once:
    [Float32.scaleB]. Unlike Lean's implementation, an exponent that does not
    fit in 32 bits preserves NaNs, infinities and the sign of zero. *)
val lean_float32_scaleb : float32_u -> lean_int -> float32_u

(** The mantissa and exponent of a [Float32], with exponent zero for a NaN or an
    infinity: [Float32.frExp]. *)
val lean_float32_frexp : float32_u -> float32 * lean_int

(** The lesser of two [Float32]s, or a NaN if either is a NaN, with [-0.] less
    than [0.]: [Float32.minimum]. *)
val lean_float32_minimum : float32_u -> float32_u -> float32_u

(** The greater of two [Float32]s, or a NaN if either is a NaN, with [0.]
    greater than [-0.]: [Float32.maximum]. *)
val lean_float32_maximum : float32_u -> float32_u -> float32_u

(** As [lean_float32_minimum], except that a number is preferred to a NaN:
    [Float32.minimumNumber]. *)
val lean_float32_minimum_number : float32_u -> float32_u -> float32_u

(** As [lean_float32_maximum], except that a number is preferred to a NaN:
    [Float32.maximumNumber]. *)
val lean_float32_maximum_number : float32_u -> float32_u -> float32_u

(** The arc cosine of a [Float], as computed by C's [acos]: [Float.acos]. *)
val acos : float# -> float#

(** The inverse hyperbolic cosine of a [Float], as computed by C's [acosh]:
    [Float.acosh]. *)
val acosh : float# -> float#

(** The arc sine of a [Float], as computed by C's [asin]: [Float.asin]. *)
val asin : float# -> float#

(** The inverse hyperbolic sine of a [Float], as computed by C's [asinh]:
    [Float.asinh]. *)
val asinh : float# -> float#

(** The arc tangent of a [Float], as computed by C's [atan]: [Float.atan]. *)
val atan : float# -> float#

(** The inverse hyperbolic tangent of a [Float], as computed by C's [atanh]:
    [Float.atanh]. *)
val atanh : float# -> float#

(** The cube root of a [Float], as computed by C's [cbrt]: [Float.cbrt]. *)
val cbrt : float# -> float#

(** A [Float] rounded up to an integer, as computed by C's [ceil]: [Float.ceil].
*)
val ceil : float# -> float#

(** The cosine of a [Float], as computed by C's [cos]: [Float.cos]. *)
val cos : float# -> float#

(** The hyperbolic cosine of a [Float], as computed by C's [cosh]: [Float.cosh].
*)
val cosh : float# -> float#

(** [e] to the power of a [Float], as computed by C's [exp]: [Float.exp]. *)
val exp : float# -> float#

(** Two to the power of a [Float], as computed by C's [exp2]: [Float.exp2]. *)
val exp2 : float# -> float#

(** A [Float] rounded down to an integer, as computed by C's [floor]:
    [Float.floor]. *)
val floor : float# -> float#

(** The natural logarithm of a [Float], as computed by C's [log]: [Float.log].
*)
val log : float# -> float#

(** The base-10 logarithm of a [Float], as computed by C's [log10]:
    [Float.log10]. *)
val log10 : float# -> float#

(** The natural logarithm of one plus a [Float], as computed by C's [log1p]:
    [Float.log1p]. *)
val log1p : float# -> float#

(** The base-2 logarithm of a [Float], as computed by C's [log2]: [Float.log2].
*)
val log2 : float# -> float#

(** A [Float] rounded to the nearest integer, with halves rounded away from
    zero, as computed by C's [round]: [Float.round]. *)
val round : float# -> float#

(** The sine of a [Float], as computed by C's [sin]: [Float.sin]. *)
val sin : float# -> float#

(** The hyperbolic sine of a [Float], as computed by C's [sinh]: [Float.sinh].
*)
val sinh : float# -> float#

(** The square root of a [Float], as computed by C's [sqrt]: [Float.sqrt]. *)
val sqrt : float# -> float#

(** The tangent of a [Float], as computed by C's [tan]: [Float.tan]. *)
val tan : float# -> float#

(** The hyperbolic tangent of a [Float], as computed by C's [tanh]:
    [Float.tanh]. *)
val tanh : float# -> float#

(** The absolute value of a [Float], as computed by C's [fabs]: [Float.abs]. *)
val fabs : float# -> float#

(** The arc tangent of the first [Float] divided by the second, in the quadrant
    of that point, as computed by C's [atan2]: [Float.atan2]. *)
val atan2 : float# -> float# -> float#

(** The first [Float] to the power of the second, as computed by C's [pow]:
    [Float.pow]. *)
val pow : float# -> float# -> float#

(** The first [Float] times the second plus the third, rounded once, as computed
    by C's [fma]: [Float.fma]. *)
val fma : float# -> float# -> float# -> float#

(** The arc cosine of a [Float32], as computed by C's [acosf]: [Float32.acos].
*)
val acosf : float32_u -> float32_u

(** The inverse hyperbolic cosine of a [Float32], as computed by C's [acoshf]:
    [Float32.acosh]. *)
val acoshf : float32_u -> float32_u

(** The arc sine of a [Float32], as computed by C's [asinf]: [Float32.asin]. *)
val asinf : float32_u -> float32_u

(** The inverse hyperbolic sine of a [Float32], as computed by C's [asinhf]:
    [Float32.asinh]. *)
val asinhf : float32_u -> float32_u

(** The arc tangent of a [Float32], as computed by C's [atanf]: [Float32.atan].
*)
val atanf : float32_u -> float32_u

(** The inverse hyperbolic tangent of a [Float32], as computed by C's [atanhf]:
    [Float32.atanh]. *)
val atanhf : float32_u -> float32_u

(** The cube root of a [Float32], as computed by C's [cbrtf]: [Float32.cbrt]. *)
val cbrtf : float32_u -> float32_u

(** A [Float32] rounded up to an integer, as computed by C's [ceilf]:
    [Float32.ceil]. *)
val ceilf : float32_u -> float32_u

(** The cosine of a [Float32], as computed by C's [cosf]: [Float32.cos]. *)
val cosf : float32_u -> float32_u

(** The hyperbolic cosine of a [Float32], as computed by C's [coshf]:
    [Float32.cosh]. *)
val coshf : float32_u -> float32_u

(** [e] to the power of a [Float32], as computed by C's [expf]: [Float32.exp].
*)
val expf : float32_u -> float32_u

(** Two to the power of a [Float32], as computed by C's [exp2f]: [Float32.exp2].
*)
val exp2f : float32_u -> float32_u

(** A [Float32] rounded down to an integer, as computed by C's [floorf]:
    [Float32.floor]. *)
val floorf : float32_u -> float32_u

(** The natural logarithm of a [Float32], as computed by C's [logf]:
    [Float32.log]. *)
val logf : float32_u -> float32_u

(** The base-10 logarithm of a [Float32], as computed by C's [log10f]:
    [Float32.log10]. *)
val log10f : float32_u -> float32_u

(** The natural logarithm of one plus a [Float32], as computed by C's [log1pf]:
    [Float32.log1p]. *)
val log1pf : float32_u -> float32_u

(** The base-2 logarithm of a [Float32], as computed by C's [log2f]:
    [Float32.log2]. *)
val log2f : float32_u -> float32_u

(** A [Float32] rounded to the nearest integer, with halves rounded away from
    zero, as computed by C's [roundf]: [Float32.round]. *)
val roundf : float32_u -> float32_u

(** The sine of a [Float32], as computed by C's [sinf]: [Float32.sin]. *)
val sinf : float32_u -> float32_u

(** The hyperbolic sine of a [Float32], as computed by C's [sinhf]:
    [Float32.sinh]. *)
val sinhf : float32_u -> float32_u

(** The square root of a [Float32], as computed by C's [sqrtf]: [Float32.sqrt].
*)
val sqrtf : float32_u -> float32_u

(** The tangent of a [Float32], as computed by C's [tanf]: [Float32.tan]. *)
val tanf : float32_u -> float32_u

(** The hyperbolic tangent of a [Float32], as computed by C's [tanhf]:
    [Float32.tanh]. *)
val tanhf : float32_u -> float32_u

(** The absolute value of a [Float32], as computed by C's [fabsf]:
    [Float32.abs]. *)
val fabsf : float32_u -> float32_u

(** The arc tangent of the first [Float32] divided by the second, in the
    quadrant of that point, as computed by C's [atan2f]: [Float32.atan2]. *)
val atan2f : float32_u -> float32_u -> float32_u

(** The first [Float32] to the power of the second, as computed by C's [powf]:
    [Float32.pow]. *)
val powf : float32_u -> float32_u -> float32_u

(** The first [Float32] times the second plus the third, rounded once, as
    computed by C's [fmaf]: [Float32.fma]. *)
val fmaf : float32_u -> float32_u -> float32_u -> float32_u
