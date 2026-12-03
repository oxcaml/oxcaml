(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/module_type_equality_errors.ml, an expect test. *)

(* Module type declarations are matched by equal module types. The errors
   say in which direction the inclusion fails, and where in the module type
   the runtime components are not in the same order. *)

module type S = sig module type T = sig type t end end
[%%expect.type {|
module type S = sig module type T = sig type t end end
|}]


(* The new definition is smaller, larger, or incomparable. *)
module type S1 = S with module type T = sig end
[%%expect.error {|
File "_", line 1, characters 17-47:
Error: In this with constraint, the new definition of T
       does not match its original definition in the constrained signature:
       At position module type T = <here>
       Module types do not match: sig end is not equal to sig type t end
       At position module type T = <here>
       The type t is required but not provided
       File "<phrase_0>", line 1, characters 40-46: Expected declaration
|}]


module type S2 = S with module type T = sig type t type u end
[%%expect.error {|
File "_", line 1, characters 17-61:
Error: In this with constraint, the new definition of T
       does not match its original definition in the constrained signature:
       At position module type T = <here>
       Module types do not match:
         sig type t end
       is not equal to
         sig type t type u end
       At position module type T = <here>
       The type u is required but not provided
       File "<phrase_2>", line 1, characters 51-57: Expected declaration
|}]


module type S3 = S with module type T = sig type t = int end
[%%expect.error {|
File "_", line 1, characters 17-60:
Error: In this with constraint, the new definition of T
       does not match its original definition in the constrained signature:
       At position module type T = <here>
       Module types do not match:
         sig type t end
       is not equal to
         sig type t = int end
       At position module type T = <here>
       Type declarations do not match: type t is not included in type t = int
       The type t is not equal to the type int
       File "<phrase_3>", line 1, characters 44-56: Expected declaration
       File "<phrase_0>", line 1, characters 40-46: Actual declaration
|}]


(* The order of values matters, because it determines the representation of
   modules. *)
module type P = sig module type T = sig val x : int val y : int end end
[%%expect.type {|
module type P = sig module type T = sig val x : int val y : int end end
|}]
module type P1 = P with module type T = sig val y : int val x : int end
[%%expect.error {|
File "_", line 1, characters 17-71:
Error: In this with constraint, the new definition of T
       does not match its original definition in the constrained signature:
       At position module type T = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the value x and the value y are not in the same order
         in the expected and actual module types.
|}]


(* The position of the permutation is printed: in a submodule, and in the
   body of a generative functor or an anonymous one. *)
module type C = sig
  module type T = sig module M : sig val x : int val y : int end end
end
[%%expect.type {|
module type C =
  sig module type T = sig module M : sig val x : int val y : int end end end
|}]
module M : C = struct
  module type T = sig module M : sig val y : int val x : int end end
end
[%%expect.error {|
File "_", lines 1-2, characters 15-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module type T = sig module M : sig val y : int val x : int end end
         end
       is not included in
         C
       Module type declarations do not match:
         module type T = sig module M : sig val y : int val x : int end end
       does not match
         module type T = sig module M : sig val x : int val y : int end end
       At position module type T = <here>
       Illegal permutation of runtime components in a module type.
         For example, in module M,
         the value y and the value x are not in the same order
         in the expected and actual module types.
|}]


module type A = sig
  module type T = functor () -> sig val x : int val y : int end
end
[%%expect.type {|
module type A =
  sig module type T = functor () -> sig val x : int val y : int end end
|}]
module M : A = struct
  module type T = functor () -> sig val y : int val x : int end
end
[%%expect.error {|
File "_", lines 1-2, characters 15-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module type T = functor () -> sig val y : int val x : int end
         end
       is not included in
         A
       Module type declarations do not match:
         module type T = functor () -> sig val y : int val x : int end
       does not match
         module type T = functor () -> sig val x : int val y : int end
       At position module type T = <here>
       Illegal permutation of runtime components in a module type.
         For example, at position () -> <here>,
         the value y and the value x are not in the same order
         in the expected and actual module types.
|}]


module type B = sig
  module type T = functor (_ : sig end) -> sig val x : int val y : int end
end
[%%expect.type {|
module type B =
  sig module type T = sig end -> sig val x : int val y : int end end
|}]
module M : B = struct
  module type T = functor (_ : sig end) -> sig val y : int val x : int end
end
[%%expect.error {|
File "_", lines 1-2, characters 15-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type T = sig end -> sig val y : int val x : int end end
       is not included in
         B
       Module type declarations do not match:
         module type T = sig end -> sig val y : int val x : int end
       does not match
         module type T = sig end -> sig val x : int val y : int end
       At position module type T = <here>
       Illegal permutation of runtime components in a module type.
         For example, at position (_) -> <here>,
         the value y and the value x are not in the same order
         in the expected and actual module types.
|}]

