(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/labels.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* PR#5835 *)
let f ~x = x + 1
[%%expect.type {|
val f : x:int -> int
|}];;
f ?x:0
[%%expect.warn {|
File "_", line 1, characters 5-6:
Warning 43 [nonoptional-label]: the label x is not optional.
|}];;
;;

let (f : x:int -> int) = fun ~y -> y
[%%expect.error {|
File "_", line 1, characters 25-36:
Error: This function should have type x:int -> int
       but its first argument is labeled ~y instead of ~x
|}]
;;
