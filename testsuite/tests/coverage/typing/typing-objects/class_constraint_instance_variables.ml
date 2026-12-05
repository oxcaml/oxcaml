(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_constraint_instance_variables.ml, an expect test. *)

(* A class constrained by a class type must have instance variables of the
   types of the class type. *)

class c = (object val x = "s" end : object val x : int end)
[%%expect.error {|
File "_", line 1, characters 11-33:
Error: The class type object val x : string end
       is not matched by the class type object val x : int end
       The instance variable x has type string but is expected to have type
         int
|}]


class c = (object val x = [] end : object val x : int list end)
[%%expect.type {|
class c : object val x : int list end
|}]

