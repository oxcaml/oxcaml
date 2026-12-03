(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-fstclassmod/package_type_errors.ml, an expect test. *)

(* A package type can constrain each type of its signature only once. *)

module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]


let f (x : (module S with type t = int and type t = int)) = x
[%%expect.error {|
File "_", line 1, characters 19-55:
Error: Multiple constraints for type t
|}]

