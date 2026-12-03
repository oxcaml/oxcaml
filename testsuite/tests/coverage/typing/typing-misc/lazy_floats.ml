(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/lazy_floats.ml, an expect test. *)

(* [lazy] of a constant or a variable is usually compiled to an already
   forced lazy value, which is the value itself; a float can't be its own
   lazy value (with flat float arrays), so it is wrapped in a block. Either
   way, forcing it gives the float. *)
let x = Lazy.force (lazy 1.5)
[%%expect.type {|
val x : float
|}]


let f (y : float) = lazy y
[%%expect.type {|
val f : float -> float lazy_t
|}]
let x = Lazy.force (f 2.5)
[%%expect.type {|
val x : float
|}]

