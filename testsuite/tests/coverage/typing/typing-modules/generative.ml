(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/generative.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Using generative functors *)

(* Without type *)
module type S = sig val x : int end
[%%expect.type {|
module type S = sig val x : int end
|}]
let v = (module struct let x = 3 end : S)
[%%expect.type {|
val v : (module S)
|}]
module F() = (val v)
[%%expect.type {|
module F : functor () -> S
|}]
module G (X : sig end) : S = F ()
[%%expect.type {|
module G : functor (X : sig end) -> S
|}]
module H (X : sig end) = (val v)
[%%expect.type {|
module H : functor (X : sig end) -> S
|}]
;;

(* Alias *)
module U = struct end
[%%expect.type {|
module U : sig end
|}]
module M1 = F()
[%%expect.type {|
module M1 : S
|}]
module M2 = F(struct end)
[%%expect.warn {|
File "_", line 1, characters 14-24:
Warning 73 [generative-application-expects-unit]: A generative functor
  should be applied to (); using (struct end) is deprecated.
|}]
[%%expect.type {|
module M2 : S
|}]
;;

module M = F(U)
[%%expect.error {|
File "_", line 1, characters 11-12:
Error: This is a generative functor. It can only be applied to ()
|}]
;;

(* Cannot coerce between applicative and generative *)
module F1 (X : sig end) = struct end
[%%expect.type {|
module F1 : functor (X : sig end) -> sig end
|}]
module F2 : () -> sig end = F1
[%%expect.error {|
File "_", line 1, characters 28-30:
Error: Signature mismatch:
       Modules do not match:
         (X : sig end) -> ...
       is not included in
         () -> ...
       The functor was expected to be generative at this position
|}]
;;

module F3 () = struct end
[%%expect.type {|
module F3 : functor () -> sig end
|}]
module F4 : functor (X : sig end) -> sig end = F3
[%%expect.error {|
File "_", line 1, characters 47-49:
Error: Signature mismatch:
       Modules do not match:
         () -> ...
       is not included in
         (X : sig end) -> ...
       The functor was expected to be applicative at this position
|}]
;;
