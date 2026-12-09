(* TEST
 oxpect;
*)

(* #13185 *)

module type S1 = sig end
module type S2 = functor (X : S1) -> sig module M = X end
[%%expect.error {|
File "_", line 1, characters 41-53:
Error: Functor arguments, such as X, cannot be aliased
|}]
[%%expect.type {|
|}]
