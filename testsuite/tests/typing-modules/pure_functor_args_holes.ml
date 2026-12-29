(* TEST
 flags = "-pure-functor-args";
 expect;
*)

(* Ways for an impure functor application to reach the argument of a path
   other than writing it there. *)

module type S = sig type t end
module B = struct type t = int end
module G (X : S) = struct type t end [@@pure]
module H (X : S) = struct type t = X.t let r = ref 0 end
module HP (X : S) = struct type t = X.t end [@@pure]
[%%expect{|
module type S = sig type t end
module B : sig type t = int end
module G : functor [@pure] (X : S) -> sig type t end
module H : functor (X : S) -> sig type t = X.t val r : int ref end
module HP : functor [@pure] (X : S) -> sig type t = X.t end
|}]

(* Destructive module substitution *)
module type T = sig module X : S type u = G(X).t end
[%%expect{|
module type T = sig module X : S type u = G(X).t end
|}]

module type T1 = T with module X := H(B)
[%%expect{|
Line 1, characters 17-40:
1 | module type T1 = T with module X := H(B)
                     ^^^^^^^^^^^^^^^^^^^^^^^
Error: This "with" constraint on "X" makes the functor "H", which is not pure,
       appear in the functor argument of "G(X)" in the constrained signature
       (because -pure-functor-args is enabled).
|}]

module type T1' = T with module X := HP(B)
[%%expect{|
module type T1' = sig type u = G(HP(B)).t end
|}]

module type U = sig module A : sig module X : S end type u = G(A.X).t end
[%%expect{|
module type U = sig module A : sig module X : S end type u = G(A.X).t end
|}]

module type T2 = U with module A.X := H(B)
[%%expect{|
Line 1, characters 17-42:
1 | module type T2 = U with module A.X := H(B)
                     ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This "with" constraint on "A.X" makes the functor "H", which is not pure,
       appear in the functor argument of "G(A.X)" in the constrained signature
       (because -pure-functor-args is enabled).
|}]

module type T3 = sig
  module X : S
  type u = G(HP(X)).t
end with module X := H(B)
[%%expect{|
Lines 1-4, characters 17-25:
1 | .................sig
2 |   module X : S
3 |   type u = G(HP(X)).t
4 | end with module X := H(B)
Error: This "with" constraint on "X" makes the functor "H", which is not pure,
       appear in the functor argument of "HP(X)" in the constrained signature
       (because -pure-functor-args is enabled).
|}]

(* An impure functor application that is not in argument position is fine *)
module type T4 = sig module X : S type u = X.t end with module X := H(B)
[%%expect{|
module type T4 = sig type u = H(B).t end
|}]

(* Non-destructive substitution keeps the name *)
module type T5 = T with module X = H(B)
[%%expect{|
module type T5 =
  sig module X : sig type t = B.t val r : int ref end type u = G(X).t end
|}]

(* Local module substitution in signatures *)
module type T6 = sig module X := H(B) type u = G(X).t end
[%%expect{|
Line 1, characters 21-37:
1 | module type T6 = sig module X := H(B) type u = G(X).t end
                         ^^^^^^^^^^^^^^^^
Error: This substitution of "X" makes the functor "H", which is not pure, appear
       in the functor argument of "G(X)" in the signature
       (because -pure-functor-args is enabled).
|}]

module type T6' = sig module X := HP(B) type u = G(X).t end
[%%expect{|
module type T6' = sig type u = G(HP(B)).t end
|}]

(* Substituting a pure functor declaration with an impure one is rejected by
   inclusion *)
module type V = sig
  module K : functor [@pure] (X : S) -> S
  type u = G(K(B)).t
end
[%%expect{|
module type V =
  sig module K : functor [@pure] (X : S) -> S type u = G(K(B)).t end
|}]

module type V1 = V with module K := H
[%%expect{|
Line 1, characters 17-37:
1 | module type V1 = V with module K := H
                     ^^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "K"
       does not match its original definition in the constrained signature:
       Modules do not match:
         functor (X : S) -> sig type t = X.t val r : int ref end
       is not included in
         functor [@pure] (X : S) -> S
       The first functor is not pure, but the second is
       (it is marked "[@pure]").
|}]

module type V2 = V with module K = H
[%%expect{|
Line 1, characters 17-36:
1 | module type V2 = V with module K = H
                     ^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "K"
       does not match its original definition in the constrained signature:
       Modules do not match:
         functor (X : S) -> sig type t = X.t val r : int ref end
       is not included in
         functor [@pure] (X : S) -> S
       The first functor is not pure, but the second is
       (it is marked "[@pure]").
|}]

(* The components of an impure functor application: the result of [H2]
   mentions its own module [N] in a functor argument, so [H2(B).u] expands to
   [G(H2(B).N).t]. *)
module H2 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  type u = G(N).t
end
[%%expect{|
module H2 :
  functor (X : S) ->
    sig module N : sig type t = X.t val r : int ref end type u = G(N).t end
|}]

type t7 = H2(B).u
let f (x : t7) : int = x
[%%expect{|
type t7 = H2(B).u
Line 2, characters 23-24:
2 | let f (x : t7) : int = x
                           ^
Error: The value "x" has type "t7" = "G(H2(B).N).t"
       but an expression was expected of type "int"
|}]

module type S2 = sig module N : S type u end
module type S3 = S2 with H2(B)
module M : S3 = H2 (B)
let f (x : M.u) : int = x
[%%expect{|
module type S2 = sig module N : S type u end
module type S3 =
  sig module N : sig type t = H2(B).N.t end type u = H2(B).u end
Line 3, characters 16-22:
3 | module M : S3 = H2 (B)
                    ^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig
           module N : sig type t = B.t val r : int ref end
           type u = G(N).t
         end
       is not included in
         S3
       Type declarations do not match:
         type u = G(N).t
       is not included in
         type u = H2(B).u
       The type "G(N).t" is not equal to the type "H2(B).u" = "G(H2(B).N).t"
|}]

open H2 (B)
let f (x : u) : int = x
[%%expect{|
module N : sig type t = B.t val r : int ref end
type u = G(N).t
Line 2, characters 22-23:
2 | let f (x : u) : int = x
                          ^
Error: The value "x" has type "u" = "G(N).t" but an expression was expected of type
         "int"
|}]

(* The same for functor types *)
module type F = functor (X : S) -> sig module N : S type u = G(N).t end
[%%expect{|
module type F = functor (X : S) -> sig module N : S type u = G(N).t end
|}]

(* Pure functors are fine. Naming the inner application in an impure functor
   does not help: [H4(B).GN.t] is [G(H4(B).N).t] by strengthening. *)
module H3 (X : S) = struct
  module N = struct type t = X.t end
  type u = G(N).t
end
type t8 = H3(B).u
module H4 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module GN = G (N)
  type u = GN.t
end
type t9 = H4(B).u
[%%expect{|
module H3 :
  functor [@pure] (X : S) ->
    sig module N : sig type t = X.t end type u = G(N).t end
type t8 = H3(B).u
module H4 :
  functor (X : S) ->
    sig
      module N : sig type t = X.t val r : int ref end
      module GN : sig type t = G(N).t end
      type u = GN.t
    end
type t9 = H4(B).u
|}]
