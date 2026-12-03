(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/external_arity.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let f a b c = a + b + c
[%%expect.type {|
val f : int -> int -> int -> int
|}]

let _ : int = Obj.magic f None None None
[%%expect.type {|

|}]



