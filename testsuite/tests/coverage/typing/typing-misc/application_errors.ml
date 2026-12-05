(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/application_errors.ml, an expect test. *)

(* Errors in applications and constructor patterns. *)

let _ = let f x = (x, x) in f 1 2
[%%expect.error {|
File "_", line 1, characters 28-33:
Error: The function f has type 'a -> 'a * 'a
       It is applied to too many arguments
File "_", line 1, characters 32-33:
  This extra argument is not expected.
|}]


type e = |
[%%expect.type {|
type e = |
|}]
let f (x : e) = match x with A -> ()
[%%expect.error {|
File "_", line 1, characters 29-30:
Error: This variant pattern is expected to have type e
       There is no constructor A within type e
|}]

