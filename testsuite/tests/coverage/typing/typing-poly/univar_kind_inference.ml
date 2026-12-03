(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/univar_kind_inference.ml, an expect test. *)

(* A universal variable must not be inferred to have a more specific kind
   than declared. In a recursive definition, the parameters of the types
   being defined are only known to be representable. *)

type 'a t = A of 'a
and u = { f : ('b : any). 'b t -> unit }
[%%expect.error {|
File "_", line 1, characters 14-38:
Error: The universal type variable 'b was declared to have kind any.
       But it was inferred to have a separable non_null representable kind
         because it instantiates an unannotated type parameter of t.
|}]


type 'a t2 = 'a
and u2 = { g : ('b : any). 'b t2 -> unit }
[%%expect.error {|
File "_", line 1, characters 15-40:
Error: The universal type variable 'b was declared to have kind any.
       But it was inferred to have a separable non_null representable kind
         because it instantiates an unannotated type parameter of t2.
|}]

