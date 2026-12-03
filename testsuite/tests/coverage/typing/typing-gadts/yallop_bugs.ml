(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/yallop_bugs.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type (_, +_) eq2 = Neq : ('a, 'b) eq2 | Refl : ('a, 'a) eq2
[%%expect.error {|
File "_", line 1, characters 38-59:
Error: In this GADT constructor definition, the variance of the 2nd parameter
       cannot be checked, because the type variable 'a appears
       in other parameters.
       In GADTS, covariant or contravariant type parameters must not depend
       on other parameters.
|}]
;;
;;

type q
[%%expect.type {|
type q
|}]
type (_, +_) eq3 = Refl : ('a, q) eq3
[%%expect.error {|
File "_", line 1, characters 19-37:
Error: In this GADT constructor definition, the variance of the 2nd parameter
       cannot be checked, because it is instantiated to the type q.
       Covariant or contravariant type parameters may only appear
       as type variables in GADT constructor definitions.
|}]
;;
;;
