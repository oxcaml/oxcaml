(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/pr5858.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S = sig class c: c end
[%%expect.error {|
File "_", line 1, characters 29-30:
Error: The class type c is not yet completely defined
|}]

