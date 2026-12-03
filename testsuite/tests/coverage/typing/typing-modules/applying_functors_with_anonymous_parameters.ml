(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/applying_functors_with_anonymous_parameters.ml, an expect test. *)

(* A functor whose parameter is anonymous can be applied in paths: its
   result doesn't depend on its argument. *)

module F (_ : sig end) = struct type t = A end
[%%expect.type {|
module F : sig end -> sig type t = A end
|}]
module X = struct end
[%%expect.type {|
module X : sig end
|}]
type u = F(X).t
[%%expect.type {|
type u = F(X).t
|}]
let a : u = A
[%%expect.type {|
val a : u
|}]
module N = F(X)
[%%expect.type {|
module N : sig type t = F(X).t = A end
|}]


(* Errors show what the application of a functor expands to. *)
module G (Y : sig end) = struct type v = F(Y).t end
[%%expect.type {|
module G : functor (Y : sig end) -> sig type v = F(Y).t end
|}]
let b : G(X).v = 1
[%%expect.error {|
File "_", line 1, characters 17-18:
Error: The constant 1 has type int but an expression was expected of type
         G(X).v = F(X).t
|}]

