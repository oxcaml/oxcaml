(* TEST
 flambda2;
 flags = "-extension small_numbers";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-float32/basics.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

;;

external f10_4 : int -> float32_u -> float32  = "foo" "bar" "float"
[%%expect.error {|
File "_", line 1, characters 0-67:
Error: Cannot use float in conjunction with types of non-value layouts.
|}]
