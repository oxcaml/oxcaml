(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/bivariant_parameters.ml, an expect test. *)

(* A bivariant parameter ([+-]) must not occur in the definition. *)
type +-'a t = 'a
[%%expect.error {|
File "_", line 1, characters 0-16:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be unrestricted,
       but it is covariant.
|}]


(* So an injective bivariant parameter ([!+-]) can only be declared for an
   abstract type.
   CR-someday: the expected variance is printed with a space before the
   comma ("injective ,"). *)
type !+-'a t = 'a list
[%%expect.error {|
File "_", line 1, characters 0-22:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be unrestricted,
       but it is covariant.
|}]

