(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/module_expression_errors.ml, an expect test. *)

(* Unpacking a first-class module creates fresh types, which applicative
   functors can't do. *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module F (X : sig end) = struct
  let m = (module struct type t = int end : S)
  module N = (val m)
end
[%%expect.error {|
File "_", line 2, characters 13-20:
Error: This expression creates fresh types.
       It is not allowed inside applicative functors.
|}]


(* The application of an anonymous functor is checked. *)
module M = (functor (X : sig type t end) -> struct end) (struct end)
[%%expect.error {|
File "_", line 1, characters 11-68:
Error: Modules do not match: sig end is not included in sig type t end
     The type t is required but not provided
     File "<phrase_2>", line 1, characters 29-35: Expected declaration
|}]


(* Recursive modules need module types. *)
module rec M = struct end
[%%expect.error {|
File "_", line 1, characters 15-25:
Error: Recursive modules require an explicit module type.
|}]


(* The module hole [_] is rejected by the type checker. *)
module M = _
[%%expect.error {|
File "_", line 1, characters 11-12:
Error: wildcard "_" not expected.
|}]

