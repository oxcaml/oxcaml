(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/functor_mismatch_explanations.ml, an expect test. *)

(* A generative parameter matches a generative parameter. *)
module H : functor () (X : sig end) -> sig end =
  functor () (X : sig type t end) -> struct end
[%%expect.error {|
File "_", line 1, characters 10-47:
Error: Signature mismatch:
       Modules do not match:
         () (X : $S2) -> ...
       is not included in
         () (X : sig end) -> ...
       1. Module types () and () match
       2. Module types do not match:
            $S2 = sig type t end
          does not include
            sig end
          The type t is required but not provided
          File "<phrase_0>", line 1, characters 22-28: Expected declaration
|}]


(* An extra anonymous argument is printed with its module type. *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module G (X : S) = struct end
[%%expect.type {|
module G : functor (X : S) -> sig end
|}]
module M = G (struct type t = int end) (struct type t = int end : S)
[%%expect.error {|
File "_", line 1, characters 11-68:
Error: This application of the functor G is ill-typed.
       These arguments:
         $S1 S
       do not match these parameters:
         (X : S) -> ...
       1. Module $S1 matches the expected module type S
       2. The following extra argument is provided S
|}]


(* A named argument given for a generative parameter. *)
module A = struct end
[%%expect.type {|
module A : sig end
|}]
module K (X : S) () = struct end
[%%expect.type {|
module K : functor (X : S) () -> sig end
|}]
module M = K (A) (A)
[%%expect.error {|
File "_", line 1, characters 11-20:
Error: This application of the functor K is ill-typed.
       These arguments:
         A A
       do not match these parameters:
         (X : S) () -> ...
       1. Modules do not match:
            A : sig end
          is not included in
            S
          The type t is required but not provided
          File "<phrase_1>", line 1, characters 20-26: Expected declaration
       2. The functor was expected to be generative at this position
|}]

