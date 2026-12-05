(* TEST
 flags = "-extension simd_beta";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-simd/boxed_vector_functions.ml, an expect test. *)

(* Functions on boxed vectors and masks compile: their arguments and results
   are boxed values. *)

let f (x : int8x16) = x
[%%expect.type {|
val f : int8x16 -> int8x16
|}]
let f (x : int16x8) = x
[%%expect.type {|
val f : int16x8 -> int16x8
|}]
let f (x : int32x4) = x
[%%expect.type {|
val f : int32x4 -> int32x4
|}]
let f (x : int64x2) = x
[%%expect.type {|
val f : int64x2 -> int64x2
|}]
let f (x : float16x8) = x
[%%expect.type {|
val f : float16x8 -> float16x8
|}]
let f (x : float32x4) = x
[%%expect.type {|
val f : float32x4 -> float32x4
|}]
let f (x : float64x2) = x
[%%expect.type {|
val f : float64x2 -> float64x2
|}]
let f (x : int8x32) = x
[%%expect.type {|
val f : int8x32 -> int8x32
|}]
let f (x : int16x16) = x
[%%expect.type {|
val f : int16x16 -> int16x16
|}]
let f (x : int32x8) = x
[%%expect.type {|
val f : int32x8 -> int32x8
|}]
let f (x : int64x4) = x
[%%expect.type {|
val f : int64x4 -> int64x4
|}]
let f (x : float16x16) = x
[%%expect.type {|
val f : float16x16 -> float16x16
|}]
let f (x : float32x8) = x
[%%expect.type {|
val f : float32x8 -> float32x8
|}]
let f (x : float64x4) = x
[%%expect.type {|
val f : float64x4 -> float64x4
|}]
let f (x : int8x64) = x
[%%expect.type {|
val f : int8x64 -> int8x64
|}]
let f (x : int16x32) = x
[%%expect.type {|
val f : int16x32 -> int16x32
|}]
let f (x : int32x16) = x
[%%expect.type {|
val f : int32x16 -> int32x16
|}]
let f (x : int64x8) = x
[%%expect.type {|
val f : int64x8 -> int64x8
|}]
let f (x : float16x32) = x
[%%expect.type {|
val f : float16x32 -> float16x32
|}]
let f (x : float32x16) = x
[%%expect.type {|
val f : float32x16 -> float32x16
|}]
let f (x : float64x8) = x
[%%expect.type {|
val f : float64x8 -> float64x8
|}]
let f (x : mask) = x
[%%expect.type {|
val f : mask -> mask
|}]

