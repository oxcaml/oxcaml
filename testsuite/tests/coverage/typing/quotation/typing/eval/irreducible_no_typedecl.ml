(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/eval/irreducible_no_typedecl.ml, an expect test. *)

#syntax quotations on

(* An eval that does not reduce, here [<[$('a)]> eval] = ['a eval] found
   under a reduced eval, is not a variant or record type: type-directed
   disambiguation finds no declaration for it, and the constructor or label
   is not accepted at that type. *)

type t = A
[%%expect.type {|
type t = A
|}]
let f (x : <[ $('a) * int ]> eval) = match x with (A, _) -> ()
[%%expect.error {|
File "_", line 1, characters 51-52:
Error: This pattern matches values of type t
       but a pattern was expected which matches values of type 'a eval
|}]


type r = { foo : int }
[%%expect.type {|
type r = { foo : int; }
|}]
let f (x : <[ $('a) * int ]> eval) = match x with ({ foo }, _) -> foo
[%%expect.error {|
File "_", line 1, characters 51-58:
Error: This pattern matches values of type r
       but a pattern was expected which matches values of type 'a eval
|}]

