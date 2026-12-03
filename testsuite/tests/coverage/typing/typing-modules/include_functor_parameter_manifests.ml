(* TEST
 flags = "-extension include_functor";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/include_functor_parameter_manifests.ml, an expect test. *)

(* An included functor's parameter is the structure so far. The functor's
   result is typed with the parameter's components standing for those of the
   structure: its types, private records, exceptions, module aliases and
   abstract module types. *)

module F (X : sig
  type u = { x : int }
  type t = u = private { x : int }
  exception E
  module N : sig end
  module A = N
  module type S
end) = struct
  type v = X.t
  exception E2 = X.E
  module B = X.A
  module type S2 = X.S
end
[%%expect.type {|
module F :
  functor
    (X : sig
           type u = { x : int; }
           type t = u = private { x : int; }
           exception E
           module N : sig end
           module A : sig end
           module type S
         end)
    ->
    sig type v = X.t exception E2 module B : sig end module type S2 = X.S end
|}]


module M = struct
  type u = { x : int }
  type t = u = private { x : int }
  exception E
  module N = struct end
  module A = N
  module type S
  include functor F
end
[%%expect.type {|
module M :
  sig
    type u = { x : int; }
    type t = u = private { x : int; }
    exception E
    module N : sig end
    module A = N
    module type S
    type v = u
    exception E2
    module B : sig end
    module type S2 = S
  end
|}]

