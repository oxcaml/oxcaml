(* TEST
 flags = "-extension simd_beta";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-simd/unboxed_external_vectors.ml, an expect test. *)

(* The C functions of the externals are an existing function of the runtime,
   [caml_obj_dup], rather than made-up names: oxpect links the test, and
   including an external in a module refers to its C function. *)

(* Every SIMD vector type can be passed to and returned from an external
   unboxed. *)
external int8x16 : (int8x16 [@unboxed]) -> (int8x16 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int8x16 : int8x16 -> int8x16 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int16x8 : (int16x8 [@unboxed]) -> (int16x8 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int16x8 : int16x8 -> int16x8 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int32x4 : (int32x4 [@unboxed]) -> (int32x4 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int32x4 : int32x4 -> int32x4 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int64x2 : (int64x2 [@unboxed]) -> (int64x2 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int64x2 : int64x2 -> int64x2 = "f" "caml_obj_dup" [@@unboxed]
|}]


external float16x8 : (float16x8 [@unboxed]) -> (float16x8 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float16x8 : float16x8 -> float16x8 = "f" "caml_obj_dup" [@@unboxed]
|}]


external float32x4 : (float32x4 [@unboxed]) -> (float32x4 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float32x4 : float32x4 -> float32x4 = "f" "caml_obj_dup" [@@unboxed]
|}]


external float64x2 : (float64x2 [@unboxed]) -> (float64x2 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float64x2 : float64x2 -> float64x2 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int8x32 : (int8x32 [@unboxed]) -> (int8x32 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int8x32 : int8x32 -> int8x32 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int16x16 : (int16x16 [@unboxed]) -> (int16x16 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int16x16 : int16x16 -> int16x16 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int32x8 : (int32x8 [@unboxed]) -> (int32x8 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int32x8 : int32x8 -> int32x8 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int64x4 : (int64x4 [@unboxed]) -> (int64x4 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int64x4 : int64x4 -> int64x4 = "f" "caml_obj_dup" [@@unboxed]
|}]


external float16x16 : (float16x16 [@unboxed]) -> (float16x16 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float16x16 : float16x16 -> float16x16 = "f" "caml_obj_dup"
  [@@unboxed]
|}]


external float32x8 : (float32x8 [@unboxed]) -> (float32x8 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float32x8 : float32x8 -> float32x8 = "f" "caml_obj_dup" [@@unboxed]
|}]


external float64x4 : (float64x4 [@unboxed]) -> (float64x4 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float64x4 : float64x4 -> float64x4 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int8x64 : (int8x64 [@unboxed]) -> (int8x64 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int8x64 : int8x64 -> int8x64 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int16x32 : (int16x32 [@unboxed]) -> (int16x32 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int16x32 : int16x32 -> int16x32 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int32x16 : (int32x16 [@unboxed]) -> (int32x16 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int32x16 : int32x16 -> int32x16 = "f" "caml_obj_dup" [@@unboxed]
|}]


external int64x8 : (int64x8 [@unboxed]) -> (int64x8 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external int64x8 : int64x8 -> int64x8 = "f" "caml_obj_dup" [@@unboxed]
|}]


external float16x32 : (float16x32 [@unboxed]) -> (float16x32 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float16x32 : float16x32 -> float16x32 = "f" "caml_obj_dup"
  [@@unboxed]
|}]


external float32x16 : (float32x16 [@unboxed]) -> (float32x16 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float32x16 : float32x16 -> float32x16 = "f" "caml_obj_dup"
  [@@unboxed]
|}]


external float64x8 : (float64x8 [@unboxed]) -> (float64x8 [@unboxed]) = "f" "caml_obj_dup"
[%%expect.type {|
external float64x8 : float64x8 -> float64x8 = "f" "caml_obj_dup" [@@unboxed]
|}]

