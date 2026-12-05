(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/type_variable_used_two_stages_lower.ml, an expect test. *)

#syntax quotations on

(* A type variable that occurs inside two layers of quotation can't be used
   outside them: it has to be quoted twice. *)

(<[fun (y : <['a]>) -> 1]>, fun (x : 'a) -> ())
[%%expect.error {|
File "_", line 1, characters 37-39:
Error: Type variable 'a is used outside any quotations,
       it already occurs inside 2 layers of quotation (<[ ... ]>).
       Hint: Consider using <[<['a]>]>.
|}]

