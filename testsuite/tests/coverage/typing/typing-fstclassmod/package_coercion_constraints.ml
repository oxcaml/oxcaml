(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-fstclassmod/package_coercion_constraints.ml, an expect test. *)

(* Coercing a package to a module type that lacks some of its constrained
   types, or whose types can't be expressed outside the package, ignores those
   constraints when relating the packages. The coercions still fail, as
   package coercions must preserve the runtime representation. *)

module type S = sig type t val x : t end
[%%expect.type {|
module type S = sig type t val x : t end
|}]
module type E = sig end
[%%expect.type {|
module type E = sig end
|}]
let f (m : (module S with type t = int)) =
  (m : (module S with type t = int) :> (module E))
[%%expect.error {|
File "_", line 1, characters 2-50:
Error: Type (module S with type t = int) is not a subtype of (module E)
|}]


module type T = sig type u type t = u end
[%%expect.type {|
module type T = sig type u type t = u end
|}]
let g (m : (module S with type t = int)) =
  (m : (module S with type t = int) :> (module T))
[%%expect.error {|
File "_", line 1, characters 2-50:
Error: Type (module S with type t = int) is not a subtype of (module T)
|}]

