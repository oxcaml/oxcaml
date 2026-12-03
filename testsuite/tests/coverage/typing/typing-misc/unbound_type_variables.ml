(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/unbound_type_variables.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* This type secretly has a type variable in it *)
type polyvariant = [> `C]
[%%expect.error {|
File "_", line 1, characters 0-25:
Error: A type variable is unbound in this type declaration.
       In type [> `C ] as 'a the variable 'a is unbound
|}]
