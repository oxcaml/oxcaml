(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/return_type.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type i = int
[%%expect.type {|
type i = int
|}]

type 'a t = T : i
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: Constraints are not satisfied in this type.
       Type i should be an instance of 'a t
|}]


