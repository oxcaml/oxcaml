(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/optbinders.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* with the usual caveat for row variables *)
module type Row = sig val poly : 'a 'b . ([> `Foo of int] as 'a) * 'b end
[%%expect.type {|
module type Row = sig val poly : [> `Foo of int ] * 'b end
|}]
module type NotRow = sig val poly : 'a 'b . (int as 'a) * 'b end
[%%expect.error {|
File "_", line 1, characters 36-60:
Error: The universal type variable 'a cannot be generalized: it is bound to
       int.
|}]
