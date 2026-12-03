(* TEST
   flags = "-no-ikinds";
   oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/predef.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t : immutable_data = int array
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The kind of type int array is mutable_data
         because it is the primitive value type array.
       But the kind of type int array must be a subkind of immutable_data
         because of the definition of t at file "<phrase_0>", line 1, characters 0-35.
|}]


