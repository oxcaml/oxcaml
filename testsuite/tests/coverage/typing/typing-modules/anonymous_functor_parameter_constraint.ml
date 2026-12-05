(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/anonymous_functor_parameter_constraint.ml, an expect test. *)

(* A [with module] constraint can name the application of a functor whose
   parameter is anonymous: its result doesn't depend on the argument, so
   [F(X).t] is [F]'s abstract type, the same for every argument. *)

module type S = sig end
[%%expect.type {|
module type S = sig end
|}]
module F (_ : S) = struct type t end
[%%expect.type {|
module F : S -> sig type t end
|}]
module X = struct end
[%%expect.type {|
module X : sig end
|}]
module type T = sig module M : sig type t end end with module M = F (X)
[%%expect.type {|
module type T = sig module M : sig type t = F(X).t end end
|}]

