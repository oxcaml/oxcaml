(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/gadt_equation_unknown_kind_intersection.ml, an expect test. *)

type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
[%%expect.type {|
type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
|}]

(* Matching [Refl] adds the equation [a = b t]. [b t]'s kind has an
   abstract base [X.k] and a with-bound on the abstract [b], so whether it
   intersects [a]'s kind [value] can't be decided: the equation is accepted
   (if they had no intersection, the match would be rejected). *)
module F (X : sig kind_ k end) = struct
  type 'a t : X.k with 'a
  let g (type a b) (w : (a, b t) eq) = match w with Refl -> ()
end
[%%expect.type {|
module F :
  functor (X : sig kind_ k end) ->
    sig type 'a t : X.k with 'a val g : ('a, 'b t) eq -> unit end
|}]

