(* TEST
 flags = "-extension module_strengthening";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/strengthening_nondep.ml, an expect test. *)

(* Removing a functor's argument from the type of its result: a module type
   strengthened with a module of the argument loses the strengthening, but
   one strengthened with another module keeps it. *)

module type S = sig module type T module M : T end
[%%expect.type {|
module type S = sig module type T module M : T end
|}]
module F (X : S) = struct module N = (X.M : X.T with X.M) end
[%%expect.type {|
module F : functor (X : S) -> sig module N : (X.T with X.M) end
|}]
module A = F (struct module type T = sig type t end module M = struct type t = int end end)
[%%expect.type {|
module A : sig module N : sig type t = int end end
|}]


module type E = sig type t end
[%%expect.type {|
module type E = sig type t end
|}]
module Q = struct type t = int end
[%%expect.type {|
module Q : sig type t = int end
|}]
module G (Y : sig module type T = E end) = struct module N = (Q : Y.T with Q) end
[%%expect.type {|
module G :
  functor (Y : sig module type T = E end) ->
    sig module N : sig type t = Q.t end end
|}]
module B = G (struct module type T = E end)
[%%expect.type {|
module B : sig module N : sig type t = Q.t end end
|}]


(* An alias to a strengthened module is strengthened by the alias. *)
module F (X : sig module type T = sig type t end module M : T module N : T with M end) =
struct
  module P = X.N
  type u = P.t
end
[%%expect.type {|
module F :
  functor
    (X : sig
           module type T = sig type t end
           module M : T
           module N : sig type t = M.t end
         end)
    -> sig module P : sig type t = X.M.t end type u = P.t end
|}]


(* Removing a submodule from a signature with a generative functor. *)
module type S = sig
  module M : sig module F : functor () -> sig end module N : sig end end
end
[%%expect.type {|
module type S =
  sig
    module M : sig module F : functor () -> sig end module N : sig end end
  end
|}]
module Q = struct end
[%%expect.type {|
module Q : sig end
|}]
module type S2 = S with module M.N := Q
[%%expect.type {|
module type S2 = sig module M : sig module F : functor () -> sig end end end
|}]


(* A functor whose parameter's module type is abstract keeps the
   strengthening of an alias to a strengthened module; applying it to a
   structure removes the strengthening with the argument's modules. *)
module F (X : sig module type T module M : T module N : T with M end) =
struct
  module P = X.N
end
[%%expect.type {|
module F :
  functor
    (X : sig
           module type T
           module M : T
           module N : (T with M [@unaliasable])
         end)
    -> sig module P : (X.T with X.M) end
|}]
module A =
  F (struct
    module type T = sig type t end
    module M = struct type t = int end
    module N = M
  end)
[%%expect.type {|
module A : sig module P : sig type t = int end end
|}]

