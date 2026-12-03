(* TEST
 flags = "-no-extension simd";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-simd/vector_sort_without_simd.ml, an expect test. *)

(* Without the [simd] extension, code can't handle values of vector
   layouts. *)
let f (type a : vec128) (x : a) = x
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: Non-value layout vec128 detected as sort for type a,
       but this requires the extension simd, which is not enabled.
       If you intended to use this layout, please add this flag to your build file.
       Otherwise, please report this error to the Jane Street compilers team.
|}]
[%%expect.type {|
val f : ('a : vec128). 'a -> 'a
|}]

