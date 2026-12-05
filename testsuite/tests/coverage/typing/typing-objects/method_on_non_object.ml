(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/method_on_non_object.ml, an expect test. *)

(* Calling a method that a type doesn't have. *)

let f (x : int) = x#m
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: This expression is not an object; it has type int
|}]


let f (o : < m : int >) = o#n
[%%expect.error {|
File "_", line 1, characters 26-27:
Error: This expression has type < m : int >
       It has no method n
|}]


type t = private < m : int; .. >
[%%expect.type {|
type t = private < m : int; .. >
|}]
let f (x : t) = x#n
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: This expression has type t
       It has no method n
|}]

