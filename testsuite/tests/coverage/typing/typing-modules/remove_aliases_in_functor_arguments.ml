(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/remove_aliases_in_functor_arguments.ml, an expect test. *)

(* [module type of M [@remove_aliases]] keeps the aliases that types use
   as functor arguments, including those reached through submodules, and
   those of an argument that is itself an application. *)

module Ord = struct type t = int let compare = compare end
[%%expect.type {|
module Ord : sig type t = int val compare : 'a -> 'a -> int end
|}]
module O = struct module Sub = Ord end
[%%expect.type {|
module O : sig module Sub = Ord end
|}]
module M = struct
  module N = struct module I = struct module J = Ord end end
  module F (X : sig end) = Ord
  module Q = struct type t = Set.Make(N.I.J).t end
  module R = struct type t = Set.Make(F(N)).t end
  module U = struct type t = Set.Make(O.Sub).t end
end
[%%expect.type {|
module M :
  sig
    module N : sig module I : sig module J = Ord @@ portable end end
    module F :
      functor (X : sig end) ->
        sig type t = int val compare : 'a -> 'a -> int end
    module Q : sig type t = Set.Make(N.I.J).t end @@ stateless
    module R : sig type t = Set.Make(F(N)).t end @@ stateless
    module U : sig type t = Set.Make(O.Sub).t end @@ stateless
  end
|}]
module type S = module type of M [@remove_aliases]
[%%expect.type {|
module type S =
  sig
    module N : sig module I : sig module J = Ord @@ portable end end
    module F :
      functor (X : sig end) ->
        sig type t = int val compare : 'a -> 'a -> int end
    module Q : sig type t = Set.Make(N.I.J).t end @@ stateless
    module R : sig type t = Set.Make(F(N)).t end @@ stateless
    module U : sig type t = Set.Make(O.Sub).t end @@ stateless
  end
|}]

