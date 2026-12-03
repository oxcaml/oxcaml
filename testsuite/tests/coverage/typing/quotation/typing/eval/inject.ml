(* TEST
 flags = "-extension runtime_metaprogramming -syntax-quotations";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/eval/inject.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

;;

let f (x : <[<[int]>]> eval eval) : int = x
[%%expect.error {|
File "_", line 1, characters 42-43:
Error: The value x has type <[<[int]>]> eval eval
       but an expression was expected of type int
       Type $(<[<[int]>]> eval) is not compatible with type int
|}]
