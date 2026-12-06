(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/constraints_on_parameters.ml, an expect test. *)

(* In a recursive definition, the constraints of a type are checked on its
   uses once all the types are defined. *)

type ('a, 'b) t = 'a * 'b constraint 'a = int
and ('c, 'd) u = ('c, 'd) t
[%%expect.error {|
File "_", line 1, characters 17-27:
Error: Constraints are not satisfied in this type.
       Type ('c, 'd) t should be an instance of (int, 'a) t
|}]


type ('a, 'b) t = 'a * 'b constraint 'a = int constraint 'b = int
and ('c, 'd) u = ('c, 'd) t
[%%expect.error {|
File "_", line 1, characters 17-27:
Error: Constraints are not satisfied in this type.
       Type ('c, 'd) t should be an instance of (int, int) t
|}]

