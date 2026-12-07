(* TEST
 flags = " -w +A ";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module Foo(Unused : sig end) = struct end;;
[%%expect.warn {|
Line 3, characters 11-17:
3 | module Foo(Unused : sig end) = struct end;;
               ^^^^^^
Warning 60 [unused-module]: unused module "Unused".
|}]
[%%expect.type {|

module Foo : functor (Unused : sig end) -> sig end
|}]

module type S = functor (Unused : sig end) -> sig end;;
[%%expect.warn {|
Line 1, characters 25-31:
1 | module type S = functor (Unused : sig end) -> sig end;;
                             ^^^^^^
Warning 67 [unused-functor-parameter]: unused functor parameter "Unused".
|}]
[%%expect.type {|
module type S = functor (Unused : sig end) -> sig end
|}]

module type S = sig
  module M (Unused : sig end) : sig end
end;;
[%%expect.warn {|
Line 2, characters 12-18:
2 |   module M (Unused : sig end) : sig end
                ^^^^^^
Warning 67 [unused-functor-parameter]: unused functor parameter "Unused".
|}]
[%%expect.type {|
module type S = sig module M : functor (Unused : sig end) -> sig end end
|}]
