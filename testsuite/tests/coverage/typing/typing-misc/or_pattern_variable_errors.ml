(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/or_pattern_variable_errors.ml, an expect test. *)

(* When both sides of an or-pattern bind variables the other side doesn't,
   the error names the first such variable in alphabetical order. *)

let f = function (x, 0) | (0, y) -> 1 | _ -> 2
[%%expect.error {|
File "_", line 1, characters 17-32:
Error: Variable x must occur on both sides of this | pattern
|}]


let f = function (y, 0) | (0, x) -> 1 | _ -> 2
[%%expect.error {|
File "_", line 1, characters 17-32:
Error: Variable x must occur on both sides of this | pattern
|}]

