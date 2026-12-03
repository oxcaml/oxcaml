(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/or_pattern_tuple_arity.ml, an expect test. *)

(* The sides of an or-pattern matching a tuple must have the same arity,
   even when the matched expression is a syntactic tuple. *)

let f x y = match x, y with ((a, b) | (a, b, _)) -> 1
[%%expect.error {|
File "_", line 1, characters 38-47:
Error: This pattern was expected to match values of type 'a * 'b,
       but it contains an extra unlabeled component.
|}]

