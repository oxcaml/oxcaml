(* TEST
 flags += " -w -53";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-bits32/basics.ml (expect test, the
   variant with flags ""), with -principal, as the expect tool also runs it: the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

;;

external f10_11 : (int32_u[@unsafe_unextended]) -> unit
  = "foo" "bar"
[%%expect.error {|
File "_", line 1, characters 19-26:
Error: Only types with layout bits8 or bits16 can be marked unsafe_unextended.
|}]
