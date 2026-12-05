(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/object_type_inherit_errors.ml, an expect test. *)

(* An object type can only include the fields of a closed object type. *)

type 'a t = 'a constraint 'a = < m : int; .. >
[%%expect.type {|
type 'a t = 'a constraint 'a = < m : int; .. >
|}]
type 'a u = 'a constraint 'a = < .. >
[%%expect.type {|
type 'a u = 'a constraint 'a = < .. >
|}]


type v = < < m : int; .. > t; p : int >
[%%expect.error {|
File "_", line 1, characters 11-28:
Error: Illegal open object type t
|}]


(* CR-someday: [< .. >] is an object type, the error should say that it is
   open, as for [v]. *)
type w = < 'a u; m : int >
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: The type < .. > is not an object type
|}]

