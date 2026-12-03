(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-layouts-box/value_inclusion_box.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

module F (X : sig val f : ('a : float64) box -> 'a box end)
  : sig val f : ('b : float64) box -> ('c : float64) box end = X
[%%expect.error {|
File "_", line 1, characters 63-64:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : float64). 'a box -> 'a box end
       is not included in
         sig val f : ('b : float64) ('c : float64). 'b box -> 'c box end
       Values do not match:
         val f : ('a : float64). 'a box -> 'a box
       is not included in
         val f : ('b : float64) ('c : float64). 'b box -> 'c box
       The type 'a box -> 'a box is not compatible with the type
         'a box -> 'b box
       Type 'a box is not compatible with type 'b box
       Type 'a is not compatible with type 'b
       File "<phrase_0>", line 1, characters 8-56: Expected declaration
       File "<phrase_0>", line 1, characters 18-54: Actual declaration
|}]
