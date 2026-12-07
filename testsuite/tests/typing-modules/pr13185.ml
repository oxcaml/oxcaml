(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* #13185 *)

module type S1 = sig end
module type S2 = functor (X : S1) -> sig module M = X end
[%%expect.error {|
Line 2, characters 41-53:
2 | module type S2 = functor (X : S1) -> sig module M = X end
                                             ^^^^^^^^^^^^
Error: Functor arguments, such as "X", cannot be aliased
|}]
[%%expect.type {|
module type S1 = sig end
|}]
