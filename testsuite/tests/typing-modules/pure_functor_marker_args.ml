(* TEST
 flags = "-pure-functor-args";
 expect;
*)

module type S = sig type t end
module Int = struct type t = int end
module F (X : S) = struct type t = X.t list end
module P (X : S) = struct type t = X.t option end [@@pure]
module Q (X : S) : S = struct type t = X.t end
module A (X : S) = struct type t = X.t let r = ref 0 end
module Abs (X : S) : sig type t end = struct type t = X.t end
[%%expect{|
module type S = sig type t end
module Int : sig type t = int end
module F : functor [@pure] (X : S) -> sig type t = X.t list end
module P : functor [@pure] (X : S) -> sig type t = X.t option end
module Q : functor [@pure] (X : S) -> S
module A : functor (X : S) -> sig type t = X.t val r : int ref end
module Abs : functor [@pure] (X : S) -> sig type t end
|}]

(* Top-level applications of impure functors are still applicative *)
type t1 = A(Int).t
let f (x : A(Int).t) : A(Int).t = x
[%%expect{|
type t1 = A(Int).t
val f : A(Int).t -> A(Int).t = <fun>
|}]

(* Pure (marked or inferred) functors can be applied in arguments *)
type t2 = F(P(Int)).t
type t3 = F(Q(Int)).t
type t4 = F(F(P(Int))).t
[%%expect{|
type t2 = F(P(Int)).t
type t3 = F(Q(Int)).t
type t4 = F(F(P(Int))).t
|}]

(* Impure ones cannot, in type expressions *)
type t5 = F(A(Int)).t
[%%expect{|
Line 1, characters 12-18:
1 | type t5 = F(A(Int)).t
                ^^^^^^
Error: The module "A(Int)" applies the functor "A", which is not pure, so it
       cannot be used as a functor argument in type expressions
       (because -pure-functor-args is enabled)
|}]

type t6 = F(P(A(Int))).t
[%%expect{|
Line 1, characters 14-20:
1 | type t6 = F(P(A(Int))).t
                  ^^^^^^
Error: The module "A(Int)" applies the functor "A", which is not pure, so it
       cannot be used as a functor argument in type expressions
       (because -pure-functor-args is enabled)
|}]

(* In module expressions, the application typechecks but is not a path *)
module C = Abs (A (Int))
module D = Abs (A (Int))
let f (x : C.t) : D.t = x
[%%expect{|
module C : sig type t end
module D : sig type t end
Line 3, characters 24-25:
3 | let f (x : C.t) : D.t = x
                            ^
Error: The value "x" has type "C.t" but an expression was expected of type "D.t"
|}]

module C = Abs (P (Int))
module D = Abs (P (Int))
let f (x : C.t) : D.t = x
[%%expect{|
module C : sig type t = Abs(P(Int)).t end
module D : sig type t = Abs(P(Int)).t end
val f : C.t -> D.t = <fun>
|}]

(* Naming the instance restores applicativity *)
module AI = A (Int)
type t7 = F(AI).t
module C = Abs (AI)
module D = Abs (AI)
let f (x : C.t) : D.t = x
[%%expect{|
module AI : sig type t = Int.t val r : int ref end
type t7 = F(AI).t
module C : sig type t = Abs(AI).t end
module D : sig type t = Abs(AI).t end
val f : C.t -> D.t = <fun>
|}]

(* Functor parameters with a pure functor type *)
module Higher (G : functor [@pure] (X : S) -> S) = struct
  type t = F(G(Int)).t
  module C = Abs (G (Int))
  module D = Abs (G (Int))
  let f (x : C.t) : D.t = x
end
[%%expect{|
module Higher :
  functor [@pure] (G : functor [@pure] (X : S) -> S) ->
    sig
      type t = F(G(Int)).t
      module C : sig type t = Abs(G(Int)).t end
      module D : sig type t = Abs(G(Int)).t end
      val f : C.t -> D.t
    end
|}]

module Higher_impure (G : functor (X : S) -> S) = struct
  type t = F(G(Int)).t
end
[%%expect{|
Line 2, characters 13-19:
2 |   type t = F(G(Int)).t
                 ^^^^^^
Error: The module "G(Int)" applies the functor "G", which is not pure, so it
       cannot be used as a functor argument in type expressions
       (because -pure-functor-args is enabled)
|}]

(* Applications of functors whose purity is forgotten by a signature *)
module L : sig module P (X : S) : sig type t end end = struct
  module P = P
end
type t8 = F(L.P(Int)).t
[%%expect{|
module L : sig module P : functor (X : S) -> sig type t end end
Line 4, characters 12-20:
4 | type t8 = F(L.P(Int)).t
                ^^^^^^^^
Error: The module "L.P(Int)" applies the functor "L.P", which is not pure, so it
       cannot be used as a functor argument in type expressions
       (because -pure-functor-args is enabled)
|}]
