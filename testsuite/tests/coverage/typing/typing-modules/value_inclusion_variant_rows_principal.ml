(* TEST
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/value_inclusion_variant_rows.ml, with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M : sig val f : ([< `A | `B ] as 'a) -> ([< `A ] as 'a) -> unit end =
  struct let f : [ `A | `B ] -> [ `A | `B ] -> unit = fun _ _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-71:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [ `A | `B ] -> [ `A | `B ] -> unit end
       is not included in
         sig val f : ([< `A ] as 'a) -> 'a -> unit end
       Values do not match:
         val f : [ `A | `B ] -> [ `A | `B ] -> unit
       is not included in
         val f : ([< `A ] as 'a) -> 'a -> unit
       The type [ `A | `B ] -> [ `A | `B ] -> unit
       is not compatible with the type ([< `A ] as 'a) -> 'a -> unit
       The second variant type does not allow tag(s) `B
       File "<phrase_0>", line 1, characters 15-70: Expected declaration
       File "<phrase_0>", line 1, characters 13-14: Actual declaration
|}]

(* A tag that may be present can be made absent. *)
module F (X : sig val f : [< `A | `B ] -> [< `A | `B ] -> unit end) :
  sig val f : ([< `A | `B ] as 'a) -> ([< `A ] as 'a) -> unit end = X
[%%expect.type {|
module F :
  functor (X : sig val f : [< `A | `B ] -> [< `A | `B ] -> unit end) ->
    sig val f : ([< `A ] as 'a) -> 'a -> unit end
|}]
