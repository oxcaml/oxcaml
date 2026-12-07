(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]
module M = struct end (* uid 0 *)
module F(X : sig end) = M
module App = F(List)
[%%expect.type {|

module M : sig end
module F : functor (X : sig end) -> sig end
module App : sig end
|}]


module M = struct end (* uid 4 *)
module F(X : sig end) = struct include M type t end
module App = F(List)
[%%expect.type {|
module M : sig end
module F : functor (X : sig end) -> sig type t end
module App : sig type t = F(List).t end
|}]

module M = struct end (* uid 9 *)
module F(X : sig end) = X
module App = F(M)
[%%expect.type {|
module M : sig end
module F : functor (X : sig end) -> sig end
module App : sig end
|}]

module Id(X : sig end) = X
module Struct = struct
  module L = List
end
[%%expect.type {|
module Id : functor (X : sig end) -> sig end
module Struct : sig module L = List end
|}]

module App = Id(List) (* this should have the App uid *)
module Proj = Struct.L
  (* this should have the Proj uid and be an alias to Struct.L *)
[%%expect.type {|
module App : sig end
module Proj = Struct.L
|}]

module F (X :sig end ) = struct module M = X end
module N = F(struct end)
module O = N.M
[%%expect.type {|
module F : functor (X : sig end) -> sig module M : sig end end
module N : sig module M : sig end end
module O = N.M
|}]
