(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/recursive.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Cyclic module type definitions should throw an error *)
module rec X : (sig module type A := X.A end)
  = struct end
[%%expect.error {|
File "_", line 1, characters 37-38:
Error: This module type is recursive. This use of the recursive module X
       within its own definition makes the module type of X depend on itself.
       Such recursive definitions of module types are not allowed.
|}]
