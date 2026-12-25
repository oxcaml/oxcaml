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

(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* [Float], [Float32] and the functions of C's mathematical library. *)

open Lean_prim
open Lean_nat

let two63 = 9223372036854775808.

let float_to_uint64 a =
  if not (0. <= a)
  then 0L
  else if a < two63
  then Int64.of_float a
  else if a < 2. *. two63
  then Int64.add (Int64.of_float (a -. two63)) Int64.min_int
  else -1L

let float_to_int64 a =
  if Float.is_nan a
  then 0L
  else if -.two63 < a
  then if a < two63 then Int64.of_float a else Int64.max_int
  else Int64.min_int

let[@inline] float_to_unsigned a limit =
  if 0. <= a
  then if a < Float.of_int limit then Float.to_int a else limit - 1
  else 0

let[@inline] float_to_signed a half =
  if Float.is_nan a
  then 0
  else if -.Float.of_int half -. 1. < a
  then if a < Float.of_int half then Float.to_int a else half - 1
  else -half

let[@inline] lean_float_add a b =
  unbox_float (Float.add (box_float a) (box_float b))

let[@inline] lean_float_sub a b =
  unbox_float (Float.sub (box_float a) (box_float b))

let[@inline] lean_float_mul a b =
  unbox_float (Float.mul (box_float a) (box_float b))

let[@inline] lean_float_div a b =
  unbox_float (Float.div (box_float a) (box_float b))

let[@inline] lean_float_negate a = unbox_float (Float.neg (box_float a))

let[@inline] lean_float_beq a b = of_bool (box_float a = box_float b)

let[@inline] lean_float_decLt a b = of_bool (box_float a < box_float b)

let[@inline] lean_float_decLe a b = of_bool (box_float a <= box_float b)

let[@inline] lean_float_isnan a = of_bool (Float.is_nan (box_float a))

let[@inline] lean_float_isfinite a = of_bool (Float.is_finite (box_float a))

let[@inline] lean_float_isinf a =
  of_bool (Float.abs (box_float a) = Float.infinity)

let[@inline] lean_float_to_float32 a = uf32 (box_float a)

let[@inline] lean_float32_to_float a = unbox_float (f32 a)

let[@inline] lean_float_to_uint8 a =
  untag (float_to_unsigned (box_float a) 0x100)

let[@inline] lean_float_to_uint16 a =
  untag (float_to_unsigned (box_float a) 0x10000)

let[@inline] lean_float_to_uint32 a =
  untag (float_to_unsigned (box_float a) 0x1_0000_0000)

let[@inline] lean_float_to_uint64 a =
  unbox_int64 (float_to_uint64 (box_float a))

let[@inline] lean_float_to_usize a =
  unbox_nativeint (Int64.to_nativeint (float_to_uint64 (box_float a)))

let[@inline] lean_float_to_int8 a = low8 (float_to_signed (box_float a) 0x80)

let[@inline] lean_float_to_int16 a =
  low16 (float_to_signed (box_float a) 0x8000)

let[@inline] lean_float_to_int32 a =
  low32 (float_to_signed (box_float a) 0x8000_0000)

let[@inline] lean_float_to_int64 a = unbox_int64 (float_to_int64 (box_float a))

let[@inline] lean_float_to_isize a =
  unbox_nativeint (Int64.to_nativeint (float_to_int64 (box_float a)))

let lean_float_to_string a =
  if Float.is_nan (box_float a)
  then "NaN"
  else Printf.sprintf "%f" (box_float a)

(* The bits of Lean's canonical quiet NaN. [Float.nan] has other bits. *)
let quiet_nan_bits = 0x7ff8_0000_0000_0000L

let quiet_nan = Int64.float_of_bits quiet_nan_bits

let lean_float_of_bits a =
  let x = Int64.float_of_bits (box_int64 a) in
  unbox_float (if Float.is_nan x then quiet_nan else x)

let lean_float_to_bits a =
  let x = box_float a in
  unbox_int64 (if Float.is_nan x then quiet_nan_bits else Int64.bits_of_float x)

(* [x] times two to the power [i], rounded once. For an exponent that does not
   fit in 32 bits, Lean's C function loses NaNs, infinities and the sign of
   zero. Here such an exponent is clamped to a bound beyond which every finite
   number has already overflowed or underflowed. *)
let scaleb x (i : lean_int) =
  let bound = 4096 in
  let n =
    if int_is_small i
    then max (-bound) (min bound (small_int_to_int i))
    else if int_is_neg i
    then -bound
    else bound
  in
  Float.ldexp x n

let lean_float_scaleb a i = unbox_float (scaleb (box_float a) i)

let frexp x : float * lean_int =
  let m, e = Float.frexp x in
  m, int_of_int (if Float.is_finite x then e else 0)

let lean_float_frexp a = frexp (box_float a)

(* The comparisons that decide the common case come first. The sign of a zero is
   read from its bits, because [Float.sign_bit] is a call to C. *)
let[@inline] negative a = Int64.compare (Int64.bits_of_float a) 0L < 0

let[@inline] minimum a b =
  if a < b
  then a
  else if b < a
  then b
  else if a = b
  then if negative a then a else b
  else a +. b

let[@inline] maximum a b =
  if a > b
  then a
  else if b > a
  then b
  else if a = b
  then if negative a then b else a
  else a +. b

let[@inline] number op a b =
  match Float.is_nan a, Float.is_nan b with
  | true, true -> a +. b
  | true, false -> b
  | false, true -> a
  | false, false -> op a b

let[@inline] lean_float_minimum a b =
  unbox_float (minimum (box_float a) (box_float b))

let[@inline] lean_float_maximum a b =
  unbox_float (maximum (box_float a) (box_float b))

let[@inline] lean_float_minimum_number a b =
  unbox_float (number minimum (box_float a) (box_float b))

let[@inline] lean_float_maximum_number a b =
  unbox_float (number maximum (box_float a) (box_float b))

(* [Float32]: conversions through [float] are exact. *)

let[@inline] lean_float32_add a b =
  unbox_float32 (f32_add (box_float32 a) (box_float32 b))

let[@inline] lean_float32_sub a b =
  unbox_float32 (f32_sub (box_float32 a) (box_float32 b))

let[@inline] lean_float32_mul a b =
  unbox_float32 (f32_mul (box_float32 a) (box_float32 b))

let[@inline] lean_float32_div a b =
  unbox_float32 (f32_div (box_float32 a) (box_float32 b))

let[@inline] lean_float32_negate a = unbox_float32 (f32_neg (box_float32 a))

let[@inline] lean_float32_beq a b =
  of_bool (f32_eq (box_float32 a) (box_float32 b))

let[@inline] lean_float32_decLt a b =
  of_bool (f32_lt (box_float32 a) (box_float32 b))

let[@inline] lean_float32_decLe a b =
  of_bool (f32_le (box_float32 a) (box_float32 b))

let[@inline] lean_float32_isnan a = of_bool (Float.is_nan (f32 a))

let[@inline] lean_float32_isfinite a = of_bool (Float.is_finite (f32 a))

let[@inline] lean_float32_isinf a = of_bool (Float.abs (f32 a) = Float.infinity)

let[@inline] lean_float32_to_uint8 a = untag (float_to_unsigned (f32 a) 0x100)

let[@inline] lean_float32_to_uint16 a =
  untag (float_to_unsigned (f32 a) 0x10000)

let[@inline] lean_float32_to_uint32 a =
  untag (float_to_unsigned (f32 a) 0x1_0000_0000)

let[@inline] lean_float32_to_uint64 a = unbox_int64 (float_to_uint64 (f32 a))

let[@inline] lean_float32_to_usize a =
  unbox_nativeint (Int64.to_nativeint (float_to_uint64 (f32 a)))

let[@inline] lean_float32_to_int8 a = low8 (float_to_signed (f32 a) 0x80)

let[@inline] lean_float32_to_int16 a = low16 (float_to_signed (f32 a) 0x8000)

let[@inline] lean_float32_to_int32 a =
  low32 (float_to_signed (f32 a) 0x8000_0000)

let[@inline] lean_float32_to_int64 a = unbox_int64 (float_to_int64 (f32 a))

let[@inline] lean_float32_to_isize a =
  unbox_nativeint (Int64.to_nativeint (float_to_int64 (f32 a)))

let lean_float32_to_string a =
  if Float.is_nan (f32 a) then "NaN" else Printf.sprintf "%f" (f32 a)

let lean_float32_of_bits a =
  let x = float32_of_bits (Int32.of_int (tag a)) in
  if Float.is_nan (float_of_float32 x) then uf32 Float.nan else unbox_float32 x

(* The bits of Lean's canonical quiet NaN of type [Float32]. *)
let quiet_nan32_bits = 0x7fc0_0000

let lean_float32_to_bits a =
  let x = box_float32 a in
  if Float.is_nan (float_of_float32 x)
  then untag quiet_nan32_bits
  else low32 (Int32.to_int (float32_to_bits x))

let lean_float32_scaleb a i = uf32 (scaleb (f32 a) i)

let lean_float32_frexp a : float32 * lean_int =
  let m, e = frexp (f32 a) in
  float32_of_float m, e

let[@inline] lean_float32_minimum a b = uf32 (minimum (f32 a) (f32 b))

let[@inline] lean_float32_maximum a b = uf32 (maximum (f32 a) (f32 b))

let[@inline] lean_float32_minimum_number a b =
  uf32 (number minimum (f32 a) (f32 b))

let[@inline] lean_float32_maximum_number a b =
  uf32 (number maximum (f32 a) (f32 b))

(* Rounding down and up is a single instruction where the processor supports it.
   Otherwise the compiler calls the C functions. *)

external round_down : float# -> float#
  = "caml_simd_float64_round_neg_inf_bytecode" "caml_simd_float64_round_neg_inf"
[@@noalloc] [@@builtin]

external round_up : float# -> float#
  = "caml_simd_float64_round_pos_inf_bytecode" "caml_simd_float64_round_pos_inf"
[@@noalloc] [@@builtin]

let[@inline] acos x = unbox_float (Float.acos (box_float x))

let[@inline] acosh x = unbox_float (Float.acosh (box_float x))

let[@inline] asin x = unbox_float (Float.asin (box_float x))

let[@inline] asinh x = unbox_float (Float.asinh (box_float x))

let[@inline] atan x = unbox_float (Float.atan (box_float x))

let[@inline] atanh x = unbox_float (Float.atanh (box_float x))

let[@inline] cbrt x = unbox_float (Float.cbrt (box_float x))

let[@inline] ceil x = round_up x

let[@inline] cos x = unbox_float (Float.cos (box_float x))

let[@inline] cosh x = unbox_float (Float.cosh (box_float x))

let[@inline] exp x = unbox_float (Float.exp (box_float x))

let[@inline] exp2 x = unbox_float (Float.exp2 (box_float x))

let[@inline] floor x = round_down x

let[@inline] log x = unbox_float (Float.log (box_float x))

let[@inline] log10 x = unbox_float (Float.log10 (box_float x))

let[@inline] log1p x = unbox_float (Float.log1p (box_float x))

let[@inline] log2 x = unbox_float (Float.log2 (box_float x))

let[@inline] round x = unbox_float (Float.round (box_float x))

let[@inline] sin x = unbox_float (Float.sin (box_float x))

let[@inline] sinh x = unbox_float (Float.sinh (box_float x))

let[@inline] sqrt x = unbox_float (Float.sqrt (box_float x))

let[@inline] tan x = unbox_float (Float.tan (box_float x))

let[@inline] tanh x = unbox_float (Float.tanh (box_float x))

let[@inline] fabs x = unbox_float (Float.abs (box_float x))

let[@inline] atan2 y x = unbox_float (Float.atan2 (box_float y) (box_float x))

let[@inline] pow x y = unbox_float (Float.pow (box_float x) (box_float y))

let[@inline] fma x y z =
  unbox_float (Float.fma (box_float x) (box_float y) (box_float z))

external c_acosf : float32_u -> float32_u = "caml_acos_float32_bytecode" "acosf"
[@@noalloc]

external c_acoshf : float32_u -> float32_u
  = "caml_acosh_float32_bytecode" "acoshf"
[@@noalloc]

external c_asinf : float32_u -> float32_u = "caml_asin_float32_bytecode" "asinf"
[@@noalloc]

external c_asinhf : float32_u -> float32_u
  = "caml_asinh_float32_bytecode" "asinhf"
[@@noalloc]

external c_atanf : float32_u -> float32_u = "caml_atan_float32_bytecode" "atanf"
[@@noalloc]

external c_atanhf : float32_u -> float32_u
  = "caml_atanh_float32_bytecode" "atanhf"
[@@noalloc]

external c_cbrtf : float32_u -> float32_u = "caml_cbrt_float32_bytecode" "cbrtf"
[@@noalloc]

external c_ceilf : float32_u -> float32_u
  = "caml_simd_float32_round_pos_inf_bytecode" "caml_simd_float32_round_pos_inf"
[@@noalloc] [@@builtin]

external c_cosf : float32_u -> float32_u = "caml_cos_float32_bytecode" "cosf"
[@@noalloc]

external c_coshf : float32_u -> float32_u = "caml_cosh_float32_bytecode" "coshf"
[@@noalloc]

external c_expf : float32_u -> float32_u = "caml_exp_float32_bytecode" "expf"
[@@noalloc]

external c_exp2f : float32_u -> float32_u = "caml_exp2_float32_bytecode" "exp2f"
[@@noalloc]

external c_floorf : float32_u -> float32_u
  = "caml_simd_float32_round_neg_inf_bytecode" "caml_simd_float32_round_neg_inf"
[@@noalloc] [@@builtin]

external c_logf : float32_u -> float32_u = "caml_log_float32_bytecode" "logf"
[@@noalloc]

external c_log10f : float32_u -> float32_u
  = "caml_log10_float32_bytecode" "log10f"
[@@noalloc]

external c_log1pf : float32_u -> float32_u
  = "caml_log1p_float32_bytecode" "log1pf"
[@@noalloc]

external c_log2f : float32_u -> float32_u = "caml_log2_float32_bytecode" "log2f"
[@@noalloc]

external c_roundf : float32_u -> float32_u
  = "caml_round_float32_bytecode" "roundf"
[@@noalloc]

external c_sinf : float32_u -> float32_u = "caml_sin_float32_bytecode" "sinf"
[@@noalloc]

external c_sinhf : float32_u -> float32_u = "caml_sinh_float32_bytecode" "sinhf"
[@@noalloc]

external c_sqrtf : float32_u -> float32_u = "caml_sqrt_float32_bytecode" "sqrtf"
[@@noalloc]

external c_tanf : float32_u -> float32_u = "caml_tan_float32_bytecode" "tanf"
[@@noalloc]

external c_tanhf : float32_u -> float32_u = "caml_tanh_float32_bytecode" "tanhf"
[@@noalloc]

external c_atan2f : float32_u -> float32_u -> float32_u
  = "caml_atan2_float32_bytecode" "atan2f"
[@@noalloc]

external c_powf : float32_u -> float32_u -> float32_u
  = "caml_power_float32_bytecode" "powf"
[@@noalloc]

external c_fmaf : float32_u -> float32_u -> float32_u -> float32_u
  = "caml_fma_float32_bytecode" "fmaf"
[@@noalloc]

(* The compiler only finds functions declared with [val] (see
   [lean_runtime.ml]). Each of these externals is therefore wrapped in a
   function. *)
let[@inline] acosf x = c_acosf x

let[@inline] acoshf x = c_acoshf x

let[@inline] asinf x = c_asinf x

let[@inline] asinhf x = c_asinhf x

let[@inline] atanf x = c_atanf x

let[@inline] atanhf x = c_atanhf x

let[@inline] cbrtf x = c_cbrtf x

let[@inline] ceilf x = c_ceilf x

let[@inline] cosf x = c_cosf x

let[@inline] coshf x = c_coshf x

let[@inline] expf x = c_expf x

let[@inline] exp2f x = c_exp2f x

let[@inline] floorf x = c_floorf x

let[@inline] logf x = c_logf x

let[@inline] log10f x = c_log10f x

let[@inline] log1pf x = c_log1pf x

let[@inline] log2f x = c_log2f x

let[@inline] roundf x = c_roundf x

let[@inline] sinf x = c_sinf x

let[@inline] sinhf x = c_sinhf x

let[@inline] sqrtf x = c_sqrtf x

let[@inline] tanf x = c_tanf x

let[@inline] tanhf x = c_tanhf x

let[@inline] fabsf x = unbox_float32 (f32_abs (box_float32 x))

let[@inline] atan2f y x = c_atan2f y x

let[@inline] powf x y = c_powf x y

let[@inline] fmaf x y z = c_fmaf x y z
