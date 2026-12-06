(* TEST
 flags = "-w -181";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-or-null/variables.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* GADTs and constraints tests. *)
type (!'a : value_or_null) dummy
[%%expect.type {|
type (!'a : value_or_null) dummy
|}]

(* This must infer ('a : value) for backwards compatibility. *)
type t = Packed : 'a dummy -> t
[%%expect.type {|
type t = Packed : 'a dummy -> t
|}]
