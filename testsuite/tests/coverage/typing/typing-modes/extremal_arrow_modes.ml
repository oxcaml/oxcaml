(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modes/extremal_arrow_modes.ml, an expect test. *)

(* Passing a function to a parameter whose function type has the most
   permissive modes, which cannot be loosened further. *)

let h (f : int @ local once nonportable unforkable yielding stateful aliased
           contended immutable dynamic
           -> int @ global many portable forkable unyielding stateless unique
                    uncontended read_write static) = ()
[%%expect.type {|
val h : (int @ local once immutable -> int @ unique stateless static) -> unit
|}]
let k g = h g
[%%expect.type {|
val k : (int @ local once immutable -> int @ unique stateless static) -> unit
|}]

