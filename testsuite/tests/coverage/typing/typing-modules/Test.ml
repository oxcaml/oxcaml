(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/Test.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* with module *)
module type S = sig type t and s = t end
[%%expect.type {|
module type S = sig type t and s = t end
|}]
module type S' = S with type t := int
[%%expect.type {|
module type S' = sig type s = int end
|}]
;;

module type S = sig module rec M : sig end and N : sig end end
[%%expect.type {|
module type S = sig module rec M : sig end and N : sig end end
|}]
module type S' = S with module M := String
[%%expect.type {|
module type S' = sig module rec N : sig end end
|}]
;;

(* PR#5993 *)
module M : sig type -'a t = private int end =
  struct type +'a t = private int end
[%%expect.error {|
File "_", line 1, characters 2-37:
Error: Signature mismatch:
       Modules do not match:
         sig type +'a t = private int end
       is not included in
         sig type -'a t = private int end
       Type declarations do not match:
         type +'a t = private int
       is not included in
         type -'a t = private int
       Their variances do not agree.
       File "<phrase_4>", line 1, characters 15-39: Expected declaration
       File "<phrase_4>", line 1, characters 9-33: Actual declaration
|}]
;;
;;

(* PR#6410 *)
module F(X : sig end) = struct let x = 3 end
[%%expect.type {|
module F : functor (X : sig end) -> sig val x : int end
|}];;
F.x
[%%expect.error {|
File "_", line 1, characters 0-1:
Error: The module F is a functor, it cannot have any components
|}];; (* fail *)
;;

type t = ..
[%%expect.type {|
type t = ..
|}]
;;

module M : sig type t += C of int end = struct type t += E of int end
[%%expect.error {|
File "_", line 1, characters 40-69:
Error: Signature mismatch:
       Modules do not match:
         sig type t += E of int end
       is not included in
         sig type t += C of int end
       The extension constructor C is required but not provided
       File "<phrase_8>", line 1, characters 25-33: Expected declaration
|}]
;;
