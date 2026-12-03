(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/parsing/keywords_in_printed_names.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

type \#virtual = int
[%%expect.type {|
type \#virtual = int
|}]
let \#method : \#virtual = 1
[%%expect.type {|
val \#method : \#virtual
|}]
