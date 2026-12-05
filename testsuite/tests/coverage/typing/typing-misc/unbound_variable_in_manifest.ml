(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/unbound_variable_in_manifest.ml, an expect test. *)

(* A type variable of the manifest of a variant or record declaration that is
   not a parameter: the error doesn't point to a constructor or a field. *)
type 'a foo = A
[%%expect.type {|
type 'a foo = A
|}]
type t = [> `X] foo = A
[%%expect.error {|
File "_", line 1, characters 0-23:
Error: A type variable is unbound in this type declaration
|}]


type 'a r = { x : int }
[%%expect.type {|
type 'a r = { x : int; }
|}]
type t = < .. > r = { x : int }
[%%expect.error {|
File "_", line 1, characters 0-31:
Error: A type variable is unbound in this type declaration
|}]

