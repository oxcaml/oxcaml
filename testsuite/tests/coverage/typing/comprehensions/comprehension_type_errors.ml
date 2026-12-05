(* TEST
 flags = "-extension comprehensions";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/comprehensions/comprehension_type_errors.ml, an expect test. *)

(* Type errors in comprehension clauses explain which part of the
   comprehension is ill-typed. *)

let x = [: x for x in 1 :]
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The constant 1 has type int but an expression was expected of type
         'a iarray
       because it is in a for-in iterator in an immutable array comprehension
|}]


let x = [: x for x = 1 to "a" :]
[%%expect.error {|
File "_", line 1, characters 26-29:
Error: This constant has type string but an expression was expected of type
         int
       because it is in a range-based for iterator stop index in a comprehension
|}]


let x = [| x for x = 1 to 3 when "a" |]
[%%expect.warn {|
File "_", line 1, characters 8-39:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 1, characters 33-36:
Error: This constant has type string but an expression was expected of type
         bool
       because it is in a when-clause in a comprehension
|}]


(* The index of a range iterator must be a variable. *)
let x = [| x for (x, y) = 1 to 3 |]
[%%expect.error {|
File "_", line 1, characters 17-23:
Error: Invalid pattern in comprehension for-range iterator: only variables and _ are allowed.
|}]

