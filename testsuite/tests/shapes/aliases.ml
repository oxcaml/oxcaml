(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]
module A = struct type t end
module B = A
[%%expect.type {|

module A : sig type t end
module B = A
|}]

type u = B.t
[%%expect.type {|
type u = B.t
|}]

module F (X : sig type t end) = X
module F' = F
[%%expect.type {|
module F : functor (X : sig type t end) -> sig type t = X.t end
module F' = F
|}]

module C = F'(A)
[%%expect.type {|
module C : sig type t = A.t end
|}]


module C = F(B)
[%%expect.type {|
module C : sig type t = B.t end
|}]

module D = C
[%%expect.type {|
module D = C
|}]

module G (X : sig type t end) = struct include X end
[%%expect.type {|
module G : functor (X : sig type t end) -> sig type t = X.t end
|}]

module E = G(B)
[%%expect.type {|
module E : sig type t = B.t end
|}]

module M = struct type t let x = 1 end
module N : sig type t end = M
module O = N
[%%expect.type {|
module M : sig type t val x : int end
module N : sig type t end
module O = N
|}]
