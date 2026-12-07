(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* #13185 *)

module type S1 = sig end
module type S2 = functor (X : S1) -> sig module M = X end
[%%expect.error {|
Line 6, characters 41-53:
6 | module type S2 = functor (X : S1) -> sig module M = X end
                                             ^^^^^^^^^^^^
Error: Functor arguments, such as "X", cannot be aliased
|}]
[%%expect.type {|

module type S1 = sig end
|}]
