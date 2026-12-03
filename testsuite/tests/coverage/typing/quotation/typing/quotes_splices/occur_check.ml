(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_splices/occur_check.ml, an expect test. *)

#syntax quotations on

(* A stage-1 type variable doesn't unify with a type that contains it under a
   splice and a quote: this would build a cyclic type. *)

let f = <[ fun (x : $(<['b]> list)) -> (x : 'b) ]>
[%%expect.error {|
File "_", line 1, characters 40-41:
Error: The value x has type $(<['b]> list)
       but an expression was expected of type 'b
       The type variable 'b occurs inside $(<['b]> list)
|}]

let f = <[ fun (x : 'b) -> (x : $(<['b]> list)) ]>
[%%expect.error {|
File "_", line 1, characters 28-29:
Error: The value x has type 'b but an expression was expected of type
         $(<['b]> list)
       The type variable 'b occurs inside $(<['b]> list)
|}]

