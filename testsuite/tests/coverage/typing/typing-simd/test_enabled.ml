(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-simd/test_enabled.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let f (a : mask# array) : mask# array = a
[%%expect.type {|
val f : mask# array -> mask# array
|}]
;;
