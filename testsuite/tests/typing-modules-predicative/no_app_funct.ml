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
Line 4, characters 35-63:
4 | module I : sig module type U end = struct module type U = T end
                                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig module type U = T end
       is not included in
         sig module type U end
       Module type declarations do not match:
         module type U = T
       does not match
         module type U
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]
