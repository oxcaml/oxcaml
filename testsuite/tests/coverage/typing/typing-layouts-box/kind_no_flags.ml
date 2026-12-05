(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-layouts-box/kind_no_flags.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* The box operator requires no extension flags *)

type t : value box
[%%expect.type {|
type t : value box
|}]


