(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/signature_inclusion_errors.ml, an expect test. *)

(* Errors in the inclusion of signatures and in functor applications. *)

(* Missing module types and class types are named as such. *)
module M : sig module type T end = struct end
[%%expect.error {|
File "_", line 1, characters 35-45:
Error: Signature mismatch:
       Modules do not match: sig end is not included in sig module type T end
       The module type T is required but not provided
       File "<phrase_0>", line 1, characters 15-28: Expected declaration
|}]


module M : sig class type ct = object end end = struct end
[%%expect.error {|
File "_", line 1, characters 48-58:
Error: Signature mismatch:
       Modules do not match:
         sig end
       is not included in
         sig class type ct = object  end end
       The class type ct is required but not provided
       File "<phrase_1>", line 1, characters 15-41: Expected declaration
       The type ct is required but not provided
       File "<phrase_1>", line 1, characters 15-41: Expected declaration
|}]


(* An abstract module type doesn't implement a concrete one. *)
module M : sig module type T = sig end end = struct module type T end
[%%expect.error {|
File "_", line 1, characters 45-69:
Error: Signature mismatch:
       Modules do not match:
         sig module type T end
       is not included in
         sig module type T = sig end end
       Module type declarations do not match:
         module type T
       does not match
         module type T = sig end
       At position module type T = <here>
       Module types do not match: T is not equal to sig end
|}]


(* An anonymous functor parameter can implement a named one. *)
module type S = sig end
[%%expect.type {|
module type S = sig end
|}]
module F : functor (X : S) -> S = functor (_ : S) -> struct end
[%%expect.type {|
module F : functor (X : S) -> S
|}]


(* The instance variables of classes have the same types. *)
module M : sig class c : object val x : int end end = struct
  class c = object val x = true end
end
[%%expect.error {|
File "_", lines 1-2, characters 54-3:
Error: Signature mismatch:
       Modules do not match:
         sig class c : object val x : bool end end
       is not included in
         sig class c : object val x : int end end
       Class declarations do not match:
         class c : object val x : bool end
       does not match
         class c : object val x : int end
       The instance variable x has type bool but is expected to have type int
|}]


(* Removing the second type of a recursive group keeps the first one. *)
module type A = sig type a and t end with type t := int
[%%expect.type {|
module type A = sig type a end
|}]


(* An applicative functor can't be applied to (). *)
module G (X : sig end) = struct end
[%%expect.type {|
module G : functor (X : sig end) -> sig end
|}]
module C = G ()
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: The functor was expected to be applicative at this position
|}]


(* Applying an anonymous functor to too many arguments. *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module K = (functor (X : S) -> struct end) (struct end) (struct end)
[%%expect.error {|
File "_", line 1, characters 11-68:
Error: This functor application is ill-typed.
       These arguments:
         (struct end) (struct end)
       do not match these parameters:
         (X : S) -> ...
       1. Modules do not match:
            (struct end)
          is not included in
            S
          The type t is required but not provided
          File "<phrase_9>", line 1, characters 20-26: Expected declaration
       2. The following extra argument is provided (struct end)
|}]


(* Generative and applicative parameters are not interchangeable. *)
module L : functor () (_ : S) -> sig end = functor (_ : S) () -> struct end
[%%expect.error {|
File "_", line 1, characters 51-75:
Error: Signature mismatch:
       Modules do not match: S () -> ... is not included in () S -> ...
       1. An argument appears to be missing with module type ()
       2. Module types S and S match
       3. An extra argument is provided of module type ()
|}]


(* Only the missing private row type is reported, not its row. *)
module M : sig type t = private [> `A] end = struct end
[%%expect.error {|
File "_", line 1, characters 45-55:
Error: Signature mismatch:
       Modules do not match:
         sig end
       is not included in
         sig type t = private [> `A ] end
       The type t is required but not provided
       File "<phrase_12>", line 1, characters 15-38: Expected declaration
|}]

