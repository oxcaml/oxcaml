(* TEST
 flags = "-rectypes";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-misc/well_founded_rectypes.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

type w = W of ('b id as 'b) and 'a id = 'a
[%%expect.error {|
File "_", line 1, characters 0-27:
Error: The definition of w contains a cycle:
         'a id as 'a contains 'a
|}]
