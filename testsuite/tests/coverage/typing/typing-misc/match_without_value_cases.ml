(* TEST
 flags = "-keywords 5.3";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/match_without_value_cases.ml, an expect test. *)

(* A [match] needs a case for values, not only for effects. *)

type _ Effect.t += E : int Effect.t
[%%expect.type {|
type _ Stdlib.Effect.t += E : int Effect.t
|}]
let f () = match () with effect E, k -> 1
[%%expect.error {|
File "_", line 1, characters 11-41:
Error: None of the patterns in this match expression match values.
|}]

