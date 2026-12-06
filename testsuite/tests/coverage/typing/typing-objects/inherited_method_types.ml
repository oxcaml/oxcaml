(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/inherited_method_types.ml, an expect test. *)

(* The methods of a class keep the types they are declared with. *)

(* A method declared with a type, then defined with another. *)
class virtual c = object method virtual m : int method m : string = "s" end
[%%expect.error {|
File "_", line 1, characters 48-71:
Error: The method m has type string but is expected to have type int
       Type string is not compatible with type int
|}]


(* An inherited private method is hidden from the parent's self type, so the
   conflict with the method of the same name is found when the method is added
   to the class. *)
class c = object method private m = 1 end
[%%expect.type {|
class c : object method private m : int end
|}]
class d = object method m : string = "s" inherit c end
[%%expect.error {|
File "_", line 1, characters 41-50:
Error: The method m has type int but is expected to have type string
       Type int is not compatible with type string
|}]


(* The self type of an immediate object must have the methods of the classes
   it inherits. *)
class c = object method n = 1 end
[%%expect.type {|
class c : object method n : int end
|}]
let o = object (_ : < m : int >) inherit c method m = 1 end
[%%expect.error {|
File "_", line 1, characters 33-42:
Error: This object is expected to have type < m : int > but actually has type
         #c
       The first object type has no method n
|}]


(* The self type of an immediate object constrained by a private row type can
   only have the methods of that type. *)
type t = private < m : int; .. >
[%%expect.type {|
type t = private < m : int; .. >
|}]
let o = object (_ : t) method m = 1 method n = 2 end
[%%expect.error {|
File "_", line 1, characters 36-48:
Error: This object is expected to have type : t
       This type does not have a method n.
|}]

