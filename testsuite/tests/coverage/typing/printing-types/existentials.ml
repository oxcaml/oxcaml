(* TEST
 oxpect;
*)

(* From testsuite/tests/printing-types/existentials.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type foo1 =
  | Foo : ('a * 'b * 'c * 'd * 'e * 'f) -> foo1
[%%expect.type {|
type foo1 = Foo : ('a * 'b * 'c * 'd * 'e * 'f) -> foo1
|}]

let bar1 x =
  match x with
  | Foo a -> a + 1
  | _ -> 0
[%%expect.error {|
File "_", line 2, characters 13-14:
Error: The value a has type $a * $b * $c * $d * $e * $f
       but an expression was expected of type int
       Hint: $a, $b, $c, $d, $e and $f are existential types
         bound by the constructor Foo.
|}]
;;


