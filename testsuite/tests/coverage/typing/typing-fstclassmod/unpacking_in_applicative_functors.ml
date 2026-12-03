(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-fstclassmod/unpacking_in_applicative_functors.ml, an expect test. *)

(* Unpacking a first-class module creates fresh types if its module type
   declares types, so it isn't allowed in the body of an applicative
   functor: an abstract module type may declare types, and so may a
   submodule. *)

module type Abstract
[%%expect.type {|
module type Abstract
|}]
module type With_submodule = sig module M : sig type t end end
module type Values = sig val x : int end
[%%expect.type {|
module type Values = sig val x : int end
|}]
module A = struct end
[%%expect.type {|
module A : sig end
|}]
module type With_alias = sig module B = A end
[%%expect.type {|
module type With_alias = sig module B = A end
|}]


module F (X : sig val m : (module Abstract) end) = struct
  module M = (val X.m)
end
[%%expect.error {|
File "_", line 1, characters 13-22:
Error: This expression creates fresh types.
       It is not allowed inside applicative functors.
|}]


module F (X : sig val m : (module With_submodule) end) = struct
  module M = (val X.m)
end
[%%expect.error {|
File "_", line 1, characters 13-22:
Error: This expression creates fresh types.
       It is not allowed inside applicative functors.
|}]


module F (X : sig val m : (module Values) end) = struct
  module M = (val X.m)
end
[%%expect.type {|
module F :
  functor (X : sig val m : (module Values) end) -> sig module M : Values end
|}]


(* An alias to another module creates no types. *)
module F (X : sig val m : (module With_alias) end) = struct
  module M = (val X.m)
end
[%%expect.type {|
module F :
  functor (X : sig val m : (module With_alias) end) ->
    sig module M : With_alias end
|}]

