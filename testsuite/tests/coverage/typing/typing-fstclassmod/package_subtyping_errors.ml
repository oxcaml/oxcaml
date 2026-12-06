(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-fstclassmod/package_subtyping_errors.ml, an expect test. *)

(* A first-class module can only be coerced to a package type when the
   runtime representations agree: no coercion of a primitive to a value, the
   same positions and the same size, also inside functors. *)
module type S1 = sig val a : int external f : int -> int = "%identity" end
[%%expect.type {|
module type S1 = sig val a : int external f : int -> int = "%identity" end
|}]
module type S2 = sig val a : int val f : int -> int end
[%%expect.type {|
module type S2 = sig val a : int val f : int -> int end
|}]
let g (x : (module S1)) = (x :> (module S2))
[%%expect.error {|
File "_", line 1, characters 26-44:
Error: Type (module S1) is not a subtype of (module S2)
       The two first-class module types differ by a coercion of
       the primitive %identity to a value.
|}]


module type T1 = sig val a : int val b : int end
[%%expect.type {|
module type T1 = sig val a : int val b : int end
|}]
module type T2 = sig val b : int val a : int end
[%%expect.type {|
module type T2 = sig val b : int val a : int end
|}]
let g (x : (module T1)) = (x :> (module T2))
[%%expect.error {|
File "_", line 1, characters 26-44:
Error: Type (module T1) is not a subtype of (module T2)
       The two first-class module types do not share
       the same positions for runtime components.
       For example, the value a occurs at the expected position of
       the value b.
|}]


module type U2 = sig val a : int end
[%%expect.type {|
module type U2 = sig val a : int end
|}]
let g (x : (module T1)) = (x :> (module U2))
[%%expect.error {|
File "_", line 1, characters 26-44:
Error: Type (module T1) is not a subtype of (module U2)
       The two first-class module types differ by their runtime size.
|}]


module type F1 = sig module F : functor (X : sig end) -> S1 end
[%%expect.type {|
module type F1 = sig module F : functor (X : sig end) -> S1 end
|}]
module type F2 = sig module F : functor (X : sig end) -> S2 end
[%%expect.type {|
module type F2 = sig module F : functor (X : sig end) -> S2 end
|}]
let g (x : (module F1)) = (x :> (module F2))
[%%expect.error {|
File "_", line 1, characters 26-44:
Error: Type (module F1) is not a subtype of (module F2)
       The two first-class module types differ by a coercion of
       the primitive %identity to a value, at position module F(X) : <here>.
|}]

