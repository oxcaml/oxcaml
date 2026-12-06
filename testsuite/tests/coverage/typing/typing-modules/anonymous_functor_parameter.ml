(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/anonymous_functor_parameter.ml, an expect test. *)

(* The result of a functor whose parameter is anonymous can't depend on the
   argument. (A functor bound to a name is strengthened, which names its
   parameter, so this functor is applied directly.) *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module X = struct type t = int end
[%%expect.type {|
module X : sig type t = int end
|}]
module Y = (functor (_ : S) -> struct type u = int end)(X)
[%%expect.type {|
module Y : sig type u = int end
|}]

