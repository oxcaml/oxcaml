(* TEST
 flags = " -short-paths ";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-short-paths/functor_application_in_error.ml, an expect test. *)

(* Printing an error can look up the components of a functor application
   that typing never needed, while compiled interfaces can't be loaded: here
   [F(A)], for the type [F(A).t] in the signature of the structure. *)

module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module F (X : S) = struct type t end
[%%expect.type {|
module F : functor (X : S) -> sig type t end
|}]
module A = struct type t = int end
[%%expect.type {|
module A : sig type t = int end
|}]
module M : sig val x : string end = struct module N = F (A) let x = 1 end
[%%expect.error {|
File "_", line 1, characters 36-73:
Error: Signature mismatch:
       Modules do not match:
         sig module N : sig type t = F(A).t end val x : int end
       is not included in
         sig val x : string end
       Values do not match: val x : int is not included in val x : string
       The type int is not compatible with the type string
       File "<phrase_3>", line 1, characters 15-29: Expected declaration
       File "<phrase_3>", line 1, characters 64-65: Actual declaration
|}]


(* Later, the application can still be used. *)
type u = F(A).t
[%%expect.type {|
type u = F(A).t
|}]

