(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/basic-more/tailannots.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let bad_annot_2 () =
  nop () [@tail];
  nop ()
[%%expect.error {|
File "_", line 1, characters 2-8:
Error: The tail-call annotation on this application is not on a tail call.
|}]


let bad_annot_3 () =
  nop () [@tail hint] [@nontail];
  nop ()
[%%expect.error {|
File "_", line 1, characters 2-8:
Error: The tail-call annotation on this application is contradictory.
|}]


