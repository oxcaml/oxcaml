(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-gadts/mcomp_existential_kinds.ml, an expect test. *)

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]

(* [V1.t] and [V2.t] could be equal as far as their names go (they come from
   functor parameters), but their constructors have existentials of
   different layouts, [float64] and [value]: no type can be both, so the
   types are incompatible and the match is refuted. *)
module G (V1 : sig type _ t = A : ('b : float64). ('b -> unit) -> int t end)
         (V2 : sig type _ t = A : 'b. ('b -> unit) -> int t end) = struct
  let f (w : (int V1.t, int V2.t) eq) = match w with _ -> .
end
[%%expect.type {|
module G :
  functor (V1 : sig type _ t = A : ('b : float64). ('b -> unit) -> int t end)
    (V2 : sig type _ t = A : ('b -> unit) -> int t end) ->
    sig val f : (int V1.t, int V2.t) eq -> 'a end
|}]

