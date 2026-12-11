(* TEST
 flags = "-dtypedtree -dno-locations";
 oxpect;
*)

module X = struct end
[%%expect.type {|
module X : sig end
|}]

module X = struct end [@foo]
[%%expect.type {|
module X : sig end
|}]

module Y = X
[%%expect.type {|
module Y = X
|}]

module type T = sig module Y = X end
[%%expect.type {|
module type T = sig module Y = X end
|}]
