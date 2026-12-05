(* TEST
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-misc/labels.ml (expect test), with -principal, as
   the expect tool also runs it: the items of it that reach code that no other
   test in stage 1 reaches, converted to oxpect. *)

;;

(* principality warning *)
let f g = ignore (g : ?x:int -> unit -> int); g ~x:3 ()
[%%expect.warn {|
File "_", line 1, characters 51-52:
Warning 18 [not-principal]: using an optional argument here is not principal.
|}]
[%%expect.type {|
val f : (?x:int -> unit -> int) -> int
|}]
