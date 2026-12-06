(* TEST
 flags = "-w -181";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-or-null/reexport.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* [@@or_null_reexport] forbids explicit representation. *)
type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]
[%%expect.error {|
File "_", line 1, characters 0-63:
Error: Invalid reexport declaration.
       Type t must not define an explicit representation.
|}]

(* [@@or_null_reexport] requires the type to be equal to ['a null]. *)
type 'a t = 'a option [@@or_null_reexport]
[%%expect.error {|
File "_", line 1, characters 0-42:
Error: Invalid reexport declaration.
       Type t must be defined equal to the primitive type or_null.
|}]

(* [@@or_null_reexport] behaves sanely in corner cases. *)
type 'a t = 'a or_null [@@or_null_reexport]
and t' = int or_null
[%%expect.type {|
type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]
and t' = int or_null
|}]
