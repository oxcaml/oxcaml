(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/occur_check_non_variable.ml, an expect test. *)

(* The occur check can fail on a type that is not a variable: here [x]'s type
   ['a list] is unified with ['a list list], which contains it. The error
   doesn't explain it as a variable occurring inside a type. *)
let f x = ignore (x : _ list); [x] = x
[%%expect.error {|
File "_", line 1, characters 37-38:
Error: The value x has type 'a list but an expression was expected of type
         'a list list
|}]


(* When the variable is unified first, the error explains the occurrence. *)
let f x = ignore (x : _ list); x = [x]
[%%expect.error {|
File "_", line 1, characters 36-37:
Error: The value x has type 'a list but an expression was expected of type 'a
       The type variable 'a occurs inside 'a list
|}]

