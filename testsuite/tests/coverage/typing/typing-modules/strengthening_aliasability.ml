(* TEST
 flags = "-extension module_strengthening";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/strengthening_aliasability.ml, an expect test. *)

(* A module whose type is strengthened with a functor's argument (which
   can't be aliased), once the functor is applied to a module that can be:
   an alias to it is strengthened with the argument, so [K.t] is [A.t]. *)

module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module F (Y : S) : sig module Z : sig type t end with Y end =
  struct module Z = Y end
[%%expect.type {|
module F : functor (Y : S) -> sig module Z : sig type t = Y.t end end
|}]
module A = struct type t = int end
[%%expect.type {|
module A : sig type t = int end
|}]
module N = F (A)
[%%expect.type {|
module N : sig module Z : sig type t = A.t end end
|}]
module K = N.Z
[%%expect.type {|
module K = N.Z
|}]
let x : K.t = 3
[%%expect.type {|
val x : K.t
|}]


(* [[@remove_aliases]] turns strengthening that can alias the submodules of
   the module into strengthening that can't. The module type [S] is
   abstract, so the strengthening of [N] can't be expanded. *)

module type S
[%%expect.type {|
module type S
|}]
module G () = struct
  module X = (val (Obj.magic 0 : (module S)))
  module N = (X : S with X)
  module type T = module type of N [@remove_aliases]
end

