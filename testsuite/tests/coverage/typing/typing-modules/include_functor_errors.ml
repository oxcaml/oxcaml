(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/include_functor_errors.ml, an expect test. *)

(* Only functors can be included with [include functor]. *)
module M = struct end
[%%expect.type {|
module M : sig end
|}]
module N = struct include functor M end
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: This module is not a functor; it has type sig end
|}]


(* The structure is passed to the included functor: its parameter must be a
   signature. *)
module F (X : functor () -> sig end) = struct end
[%%expect.type {|
module F : functor (X : functor () -> sig end) -> sig end
|}]
module N = struct include functor F end
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: The type of this functor is:
       functor (X : functor () -> sig end) -> sig end. 
       Its parameter is not a signature.
|}]

