(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/assigning_non_instance_variables.ml, an expect test. *)

(* Only instance variables (and mutable variables) can be assigned. In an
   instance variable's initialiser, the object's other instance variables,
   [self] and the ancestors aren't available. *)

class c = object val mutable x = 1 val y = (x <- 2) end
[%%expect.error {|
File "_", line 1, characters 43-51:
Error: The instance variable x cannot be accessed from the definition of
       another instance variable
|}]


class c = object (self) val y = (self <- 2) end
[%%expect.error {|
File "_", line 1, characters 32-43:
Error: The value self is not an instance variable or mutable variable
|}]


class d = object end
[%%expect.type {|
class d : object  end
|}]
class c = object inherit d as super val y = (super <- 2) end
[%%expect.error {|
File "_", line 1, characters 44-56:
Error: The value super is not an instance variable or mutable variable
|}]


class c = object val y = (z <- 2) end
[%%expect.error {|
File "_", line 1, characters 25-33:
Error: Unbound instance variable or mutable variable z
|}]


let f () = let mutable x = (x <- 1; 0) in x
[%%expect.warn {|
File "_", line 1, characters 23-24:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 1, characters 28-34:
Error: Unbound instance variable or mutable variable x
|}]


(* Nor can a function being defined without [rec]. *)
let x () = x <- 1
[%%expect.error {|
File "_", line 1, characters 11-17:
Error: Unbound instance variable or mutable variable x
|}]

