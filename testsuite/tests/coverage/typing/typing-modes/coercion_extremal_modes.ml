(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modes/coercion_extremal_modes.ml, an expect test. *)

(* A coercion [(f :> t)] accepts functions whose arguments may have weaker
   modes than in [t] (and whose results may have stronger ones). When the
   argument of a function in a contravariant position already has the
   strongest mode on every axis, or an argument in a covariant position already
   has the weakest mode, there is nothing to relax: the source type of the
   coercion is the target type. ([s] is abstract, so it crosses no modes.) *)

type s
[%%expect.type {|
type s
|}]


let g f =
  (f :> (s @ global many portable forkable unyielding stateless
             unique uncontended read_write static -> unit) -> unit)
[%%expect.type {|
val g :
  ((s @ unique stateless static -> unit) -> unit) ->
  (s @ unique stateless static -> unit) -> unit
|}]


let h f =
  (f :> s @ local once nonportable unforkable yielding stateful
            aliased contended immutable -> unit)
[%%expect.type {|
val h :
  (s @ local once immutable -> unit) -> s @ local once immutable -> unit
|}]

