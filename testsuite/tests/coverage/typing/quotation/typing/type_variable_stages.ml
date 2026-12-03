(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/type_variable_stages.ml, an expect test. *)

#syntax quotations on

(* A type variable bound by a polymorphic type or an alias outside a quote
   cannot be used inside the quote. *)

type t = { f : 'a. 'a -> <[ 'a ]> expr }
[%%expect.error {|
File "_", line 1, characters 28-30:
Error: Type variable 'a is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using $'a.
|}]


type u = (int as 'x) * <[ 'x ]> expr
[%%expect.error {|
File "_", line 1, characters 26-28:
Error: Type variable 'x is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using $'x.
|}]

