(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_constructor_type_mismatch.ml, an expect test. *)

(* Using [new d] in a class of the same recursive definition fixes the type
   of the constructor of [d] before [d] is typed. *)
class c = object method m : int -> d = new d end
and d (x : bool) = object end
[%%expect.error {|
File "_", line 1, characters 0-29:
Error: The expression new d has type bool -> d but is used with type int -> d
       Type bool is not compatible with type int
|}]

