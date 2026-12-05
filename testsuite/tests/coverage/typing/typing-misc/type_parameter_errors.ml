(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/type_parameter_errors.ml, an expect test. *)

(* Type parameters are distinct variables, and a type declaration can't
   use a wildcard. *)

type ('a, 'a) t
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: A type parameter occurs several times
|}]


type t = _ list
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: A type wildcard _ is not allowed in this type declaration.
|}]

