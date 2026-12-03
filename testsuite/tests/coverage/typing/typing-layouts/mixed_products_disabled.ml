(* TEST
 flags = "-no-extension layouts";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/mixed_products_disabled.ml, an expect test. *)

(* Mixed records and constructors need the layouts extension. *)
type t = { x : float#; y : int }
[%%expect.error {|
File "_", line 1, characters 0-32:
Error: The appropriate layouts extension is not enabled.
You must enable -extension layouts to use this feature.
|}]

