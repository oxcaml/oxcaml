(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/typetexp_errors.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type mismatched = [< `A of int | `B of float > `B `C]
[%%expect.error {|
File "_", line 1, characters 18-53:
Error: The constructor `C is missing from the upper bound (between < and >)
       of this polymorphic variant but is present in
       its lower bound (after >).
Hint: Either add `C in the upper bound, or remove it from the lower bound.
|}]


type ('_a) underscored = A of '_a
[%%expect.error {|
File "_", line 1, characters 6-9:
Error: The type variable name '_a is not allowed in programs
|}]


