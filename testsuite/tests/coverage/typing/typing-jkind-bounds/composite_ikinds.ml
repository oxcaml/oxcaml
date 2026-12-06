(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/composite_ikinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(***********************************************************************)
type ('a : immutable_data) t = Flat | Nested of 'a t t
[%%expect.type {|
type ('a : immutable_data) t = Flat | Nested of 'a t t
|}]
