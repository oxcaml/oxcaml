(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/pr6934.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type nonrec t = A : t
[%%expect.error {|
File "_", line 1, characters 16-21:
Error: GADT case syntax cannot be used in a nonrec block.
|}]

