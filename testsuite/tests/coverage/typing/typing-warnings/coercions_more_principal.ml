(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/coercions.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

[@@@oxpect.stop_after "typing"];;

(* comment 9644 of PR#6000 *)

fun b -> if b then format_of_string "x" else "y"
[%%expect.warn {|
File "_", line 1, characters 45-48:
Warning 18 [not-principal]: this coercion to format6 is not principal.
|}]
[%%expect.type {|

|}]
