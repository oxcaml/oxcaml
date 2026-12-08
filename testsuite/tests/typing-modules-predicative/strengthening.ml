(* TEST
 expect;
*)

(* Strengthening turns abstract module type declarations into paths, so a
   strengthened module type may be small even when the unstrengthened one is
   large. *)

(* V is lazily strengthened: Y has type Q.S strengthened with Q.X. *)
module Lazy_strengthen
    (Q : sig module type S = sig module type A end  module X : S end) =
struct
  module type V = sig module Y : Q.S with Q.X end
  module I : sig module type T end = struct module type T = V end
end
[%%expect{|
Line 5, characters 37-65:
5 |   module I : sig module type T end = struct module type T = V end
                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig module type T = V end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = V
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]

(* An alias denotes the strengthened type of its target. *)
module N : sig module type A end = struct module type A = sig end end
module type Alias = sig module Y = N end
module Alias_inst : sig module type T end = struct module type T = Alias end
[%%expect{|
module N : sig module type A end
module type Alias = sig module Y = N end
Line 3, characters 44-76:
3 | module Alias_inst : sig module type T end = struct module type T = Alias end
                                                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig module type T = Alias end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = Alias
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]

(* Strengthening an applicative functor strengthens its result. *)
module Functor_strengthen
    (Q : sig
       module type S = functor (Z : sig end) -> sig module type A end
       module G : S
     end) =
struct
  module type V = sig module H : Q.S with Q.G end
  module I : sig module type T end = struct module type T = V end
end
[%%expect{|
Line 8, characters 37-65:
8 |   module I : sig module type T end = struct module type T = V end
                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig module type T = V end
       is not included in
         sig module type T end
       Module type declarations do not match:
         module type T = V
       does not match
         module type T
       An abstract module type can only be instantiated by a small module
       type, but this module type is large because it contains the abstract
       module type "A".
|}]
