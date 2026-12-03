(* TEST
 flags = "-no-extension layouts";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/sorts_without_layouts.ml: items of it whose
   translation oxpect reaches only when no later item fails in translation
   (oxpect translates the items of a file last to first, and stops at the first
   error), converted to oxpect. *)

let f (x : float32_u) = x
[%%expect.error {|
File "_", line 1, characters 24-25:
Error: Non-value layout float32 detected as sort for type float32_u,
       but this requires the extension layouts, which is not enabled.
       If you intended to use this layout, please add this flag to your build file.
       Otherwise, please report this error to the Jane Street compilers team.
|}]
[%%expect.type {|
val f : float32_u -> float32_u
|}]
