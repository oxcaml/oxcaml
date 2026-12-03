(* TEST
 flags += " -w -53";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-products/typing_misc_unboxed_records.ml
   (expect test), with -principal, as the expect tool also runs it: the items of
   it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

type mono = #{foo:int}
type unboxed = mono = #{foo:int} [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-44:
Error: This type cannot be unboxed because
       [@@unboxed] may not be used on unboxed records.
|}]
