(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-modules/with_constraint_definitions.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* The arities must agree. *)
module type S = sig type 'a t = A end
[%%expect.type {|
module type S = sig type 'a t = A end
|}]
module type T = S with type t = int
[%%expect.error {|
File "_", line 1, characters 16-35:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = int
       is not included in
         type 'a t = A
       They have different arities.
       File "<phrase_0>", line 1, characters 20-33: Expected declaration
       File "<phrase_1>", line 1, characters 23-35: Actual declaration
|}]
