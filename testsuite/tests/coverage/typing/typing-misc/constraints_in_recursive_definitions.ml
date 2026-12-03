(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-misc/constraints_in_recursive_definitions.ml (expect
   test): the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

type t = A of bool c and 'a c = 'a constraint 'a = int
[%%expect.error {|
File "_", line 1, characters 14-20:
Error: Constraints are not satisfied in this type.
       Type bool c should be an instance of int c = int
|}]
