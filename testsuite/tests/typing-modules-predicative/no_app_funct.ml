(* TEST
 flags = "-no-app-funct";
 expect;
*)

(* Without applicative functors, strengthening does not strengthen functor
   results, so the alias G has a type declaring the abstract module type
   A. *)
module F : functor (X : sig end) -> sig module type A end =
  functor (X : sig end) -> struct module type A = sig end end
module type T = sig module G = F end
module I : sig module type U end = struct module type U = T end
[%%expect{|
module F : functor (X : sig end) -> sig module type A end
module type T = sig module G = F end
module I : sig module type U end
|}]
