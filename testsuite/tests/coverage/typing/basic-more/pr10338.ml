(* TEST
 oxpect;
*)

(* From testsuite/tests/basic-more/pr10338.ml: the items of it that reach code
   in typing/ that no other coverage test reaches, converted to oxpect. *)

let f ?(s="hello") = function x when (print_endline s; true) -> x
[%%expect.warn {|
File "_", line 1, characters 21-65:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  All clauses in this pattern-matching are guarded.
|}];;
