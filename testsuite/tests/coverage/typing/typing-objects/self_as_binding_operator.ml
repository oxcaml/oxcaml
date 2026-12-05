(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/self_as_binding_operator.ml, an expect test. *)

(* The self variable of an object can be named like a binding operator. A
   binding operator then refers to self, which is not a function. *)

let o = object (( let* )) method m = let* y = 1 in y end
[%%expect.error {|
File "_", line 1, characters 37-41:
Error: The operator let* has type < m : 'a > but it was expected to have type
         'b -> ('c -> 'd) -> 'e
|}]

