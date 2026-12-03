(* TEST
 flags = "-kind-verbosity 1";
 oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/verbosity/verbosity1.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t : immutable_data
[%%expect.type {|
type t : value non_float mod forkable unyielding many stateless immutable
|}]


