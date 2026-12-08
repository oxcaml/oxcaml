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
module Lazy_strengthen :
  functor (Q : sig module type S = sig module type A end module X : S end) ->
    sig
      module type V = sig module Y : sig module type A = Q.X.A end end
      module I : sig module type T end
    end
|}]

(* An alias denotes the strengthened type of its target. *)
module N : sig module type A end = struct module type A = sig end end
module type Alias = sig module Y = N end
module Alias_inst : sig module type T end = struct module type T = Alias end
[%%expect{|
module N : sig module type A end
module type Alias = sig module Y = N end
module Alias_inst : sig module type T end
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
module Functor_strengthen :
  functor
    (Q : sig
           module type S = functor (Z : sig end) -> sig module type A end
           module G : S
         end)
    ->
    sig
      module type V =
        sig
          module H :
            functor (Z : sig end) -> sig module type A = Q.G(Z).A end
        end
      module I : sig module type T end
    end
|}]
