(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/nondep_variance_of_functors.ml, an expect test. *)

(* Applying a functor to a structure removes the argument from the type of
   the result. Types that depend on it can be dropped where they are
   abstracted (in covariant positions) or required (in contravariant
   positions), but not in module type definitions, where they have to stay
   exactly as they are. *)

module F (X : sig type t end) = struct
  module G (Y : sig module H : functor (Z : sig val x : X.t end) -> sig end end)
    = struct end
end
[%%expect.type {|
module F :
  functor (X : sig type t end) ->
    sig
      module G :
        functor
          (Y : sig
                 module H : functor (Z : sig val x : X.t end) -> sig end
               end)
          -> sig end
    end
|}]
module M = F (struct type t = int end)
[%%expect.type {|
module M :
  sig
    module G :
      functor
        (Y : sig module H : functor (Z : sig val x : int end) -> sig end end)
        -> sig end
  end
|}]


module F (X : sig type t end) = struct
  module type S = functor (Y : sig val x : X.t end) -> sig end
end
[%%expect.type {|
module F :
  functor (X : sig type t end) ->
    sig module type S = functor (Y : sig val x : X.t end) -> sig end end
|}]
module M = F (struct type t = int end)
[%%expect.type {|
module M :
  sig module type S = functor (Y : sig val x : int end) -> sig end end
|}]

