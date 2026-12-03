(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/nondep_package_paths.ml, an expect test. *)

(* When the argument of a functor application is not a path, the result's
   signature can't mention the parameter: package types mentioning it are
   replaced by their expansion if there is one, and the types that use them
   become abstract otherwise. *)

module type Top = sig type t val x : t end
[%%expect.type {|
module type Top = sig type t val x : t end
|}]


module F (X : sig module type T = Top type t = int end) = struct
  type u = (module X.T with type t = X.t)
end
[%%expect.type {|
module F :
  functor (X : sig module type T = Top type t = int end) ->
    sig type u = (module X.T with type t = X.t) end
|}]
module G = F (struct module type T = Top type t = int end)
[%%expect.type {|
module G : sig type u = (module Top with type t = int) end
|}]


module F (X : sig module type T = sig type t end end) = struct
  type u = (module X.T)
end
[%%expect.type {|
module F :
  functor (X : sig module type T = sig type t end end) ->
    sig type u = (module X.T) end
|}]
module G = F (struct module type T = sig type t end end)
[%%expect.type {|
module G : sig type u : value non_float end
|}]


(* Classes and virtual classes. *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module K (X : S) = struct class virtual c = object method virtual m : X.t end end
[%%expect.type {|
module K :
  functor (X : S) ->
    sig class virtual c : object method virtual m : X.t end end
|}]
module L = K (struct type t = int end)
[%%expect.type {|
module L : sig class virtual c : object method virtual m : int end end
|}]

