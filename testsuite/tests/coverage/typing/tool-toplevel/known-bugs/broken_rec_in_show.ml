(* TEST
 oxpect;
*)

(* From testsuite/tests/tool-toplevel/known-bugs/broken_rec_in_show.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type nonrec s = Foo of t
[%%expect.error {|
File "_", line 1, characters 23-24:
Error: Unbound type constructor t
|}]
;;

(* this output is CORRECT, it elides the unnecessary nonrec keyword *)
;;
