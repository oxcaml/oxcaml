(* TEST
 flags = " -w +A ";
 oxpect;
*)

module Foo(Unused : sig end) = struct end;;
[%%expect.warn {|
File "_", line 1, characters 11-17:
Warning 60 [unused-module]: unused module Unused.
|}]
[%%expect.type {|
module Foo : functor (Unused : sig end) -> sig end
|}]

module type S = functor (Unused : sig end) -> sig end;;
[%%expect.warn {|
File "_", line 1, characters 25-31:
Warning 67 [unused-functor-parameter]: unused functor parameter Unused.
|}]
[%%expect.type {|
module type S = functor (Unused : sig end) -> sig end
|}]

module type S = sig
  module M (Unused : sig end) : sig end
end;;
[%%expect.warn {|
File "_", line 1, characters 12-18:
Warning 67 [unused-functor-parameter]: unused functor parameter Unused.
|}]
[%%expect.type {|
module type S = sig module M : functor (Unused : sig end) -> sig end end
|}]
