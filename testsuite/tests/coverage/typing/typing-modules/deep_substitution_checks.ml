(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/deep_substitution_checks.ml, an expect test. *)

(* A deep destructive substitution [with type M.N.t := ...] changes the
   modules containing [t], so the applicative functor types applied to them
   are checked again. *)
module F (X : sig end) = struct type t end
[%%expect.type {|
module F : functor (X : sig end) -> sig type t end
|}]
module G (X : sig type t end) = struct type t end
[%%expect.type {|
module G : functor (X : sig type t end) -> sig type t end
|}]


(* Applications that stay well typed are accepted: to a changed module, to an
   unrelated one, and to an application. *)
module E = struct end
[%%expect.type {|
module E : sig end
|}]
module type T = sig
  module M : sig module N : sig type t end end
  type u = F(M).t
  type v = F(E).t
  type w = F(F(M)).t
end
[%%expect.type {|
module type T =
  sig
    module M : sig module N : sig type t end end
    type u = F(M).t
    type v = F(E).t
    type w = F(F(M)).t
  end
|}]
module type T2 = T with type M.N.t := int
[%%expect.type {|
module type T2 =
  sig
    module M : sig module N : sig end end
    type u = F(M).t
    type v = F(E).t
    type w = F(F(M)).t
  end
|}]


(* An application to a module that no longer has [t] is ill-typed. *)
module type T3 = sig
  module M : sig module N : sig type t end end
  type u = G(M.N).t
end
[%%expect.type {|
module type T3 =
  sig module M : sig module N : sig type t end end type u = G(M.N).t end
|}]
module type T4 = T3 with type M.N.t := int
[%%expect.error {|
File "_", line 1, characters 17-42:
Error: This with constraint on M.N.t makes the applicative functor 
       type G(M.N).t ill-typed in the constrained signature:
       Modules do not match: sig end is not included in sig type t end
       The type t is required but not provided
       File "<phrase_1>", line 1, characters 18-24: Expected declaration
|}]


(* A substituted module can't be aliased. *)
module type T7 = sig
  module M : sig module N : sig type t end end
  module K = M.N
end
[%%expect.type {|
module type T7 =
  sig module M : sig module N : sig type t end end module K = M.N end
|}]
module type T8 = T7 with type M.N.t := int
[%%expect.error {|
File "_", line 1, characters 17-42:
Error: This with constraint on M.N.t changes M.N, which is aliased 
       in the constrained signature (as K).
|}]

