(* TEST
 flags = "-no-extension layouts";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/sorts_without_layouts.ml, an expect test. *)

(* Without the [layouts] extension, code can't handle values of non-value
   layouts, which some predefined types still have. *)
let f (x : float#) = x
[%%expect.type {|
val f : float# -> float#
|}]


let f (x : float32_u) = x
[%%expect.type {|
val f : float32_u -> float32_u
|}]


let f (x : int8x16#) = x
[%%expect.error {|
File "_", line 1, characters 23-24:
Error: Non-value layout vec128 detected as sort for type int8x16#,
       but this requires the extension layouts, which is not enabled.
       If you intended to use this layout, please add this flag to your build file.
       Otherwise, please report this error to the Jane Street compilers team.
|}]
[%%expect.type {|
val f : int8x16# -> int8x16#
|}]

