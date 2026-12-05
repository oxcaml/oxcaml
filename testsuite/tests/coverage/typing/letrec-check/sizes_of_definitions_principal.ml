(* TEST
 flags = "-extension-universe alpha";
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/letrec-check/sizes_of_definitions.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let rec x = List.length [] and f () = x
[%%expect.type {|
val x : int
val f : unit -> int
|}]
