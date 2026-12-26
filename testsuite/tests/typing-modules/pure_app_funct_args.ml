(* TEST
 flags = "-pure-app-funct-args";
 expect;
*)

module type S = sig type t end
module F (X : S) = struct type t = X.t list end
module G (X : S) = struct type t = X.t option end
module Int = struct type t = int end
[%%expect{|
module type S = sig type t end
module F : functor [@pure] (X : S) -> sig type t = X.t list end
module G : functor [@pure] (X : S) -> sig type t = X.t option end
module Int : sig type t = int end
|}]

(* Applications to module paths are still applicative *)
module A = F (Int)
module B = F (Int)
let f (x : A.t) : B.t = x
let g (x : A.t) : F(Int).t = x
[%%expect{|
module A : sig type t = Int.t list end
module B : sig type t = Int.t list end
val f : A.t -> B.t = <fun>
val g : A.t -> F(Int).t = <fun>
|}]

(* Arguments that are functor applications are not *)
module C = F (G (Int))
module D = F (G (Int))
let f (x : C.t) : D.t = x
[%%expect{|
module C : sig type t = Int.t option list end
module D : sig type t = Int.t option list end
val f : C.t -> D.t = <fun>
|}]

module type Abs = sig type t end
module H (X : S) : Abs = struct type t = X.t end
module E = H (G (Int))
module E' = H (G (Int))
let f (x : E.t) : E'.t = x
[%%expect{|
module type Abs = sig type t end
module H : functor [@pure] (X : S) -> Abs
module E : Abs
module E' : Abs
Line 5, characters 25-26:
5 | let f (x : E.t) : E'.t = x
                             ^
Error: The value "x" has type "E.t" but an expression was expected of type "E'.t"
|}]

(* Naming the argument restores applicativity *)
module GI = G (Int)
module E = H (GI)
module E' = H (GI)
let f (x : E.t) : E'.t = x
[%%expect{|
module GI : sig type t = Int.t option end
module E : sig type t = H(GI).t end
module E' : sig type t = H(GI).t end
val f : E.t -> E'.t = <fun>
|}]

(* Such paths cannot be written in types *)
type t = F(G(Int)).t
[%%expect{|
Line 1, characters 11-17:
1 | type t = F(G(Int)).t
               ^^^^^^
Error: The module "G(Int)" contains a functor application, it cannot be used as
       a functor argument in type expressions
       (because -pure-app-funct-args is enabled)
|}]

type t = F(GI).t
[%%expect{|
type t = F(GI).t
|}]

(* Dependencies on the argument must be eliminated *)
module K (X : S) = struct type t = X.t * X.t end
module L = K (G (Int))
[%%expect{|
module K : functor [@pure] (X : S) -> sig type t = X.t * X.t end
module L : sig type t = Int.t option * Int.t option end
|}]

module M (X : S) : sig type u = X.t end = struct type u = X.t end
module Bad = M (H (Int))
[%%expect{|
module M : functor [@pure] (X : S) -> sig type u = X.t end
module Bad : sig type u = H(Int).t end
|}]
