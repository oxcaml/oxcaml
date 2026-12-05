(* TEST
 flags = "-no-extension small_numbers";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-small-numbers/sort_without_small_numbers.ml, an expect test. *)

(* Without the [small_numbers] extension, code can't handle values of layout
   [untagged_immediate]. *)
(* CR-someday: the error should say that [small_numbers] is required: the
   [layouts] extension is enabled. *)
let f (type a : untagged_immediate) (x : a) = x
[%%expect.error {|
File "_", line 1, characters 46-47:
Error: Non-value layout untagged_immediate detected as sort for type 
       a, but this requires extension layouts, which is not enabled.
       If you intended to use this layout, please add this flag to your build file.
       Otherwise, please report this error to the Jane Street compilers team.
|}]
[%%expect.type {|
val f : ('a : untagged_immediate). 'a -> 'a
|}]

