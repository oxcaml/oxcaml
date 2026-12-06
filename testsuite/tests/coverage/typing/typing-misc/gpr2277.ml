(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/gpr2277.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Variable names starting with _ are reserved for the compiler. *)
let k (type _weak1) (x : _weak1) = x
[%%expect.type {|
val k : 'a -> 'a
|}]
