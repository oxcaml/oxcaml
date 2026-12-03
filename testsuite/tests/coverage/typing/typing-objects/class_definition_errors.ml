(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_definition_errors.ml, an expect test. *)

(* Errors in the fields of class definitions and class types. *)

(* A class body defines each field at most once. *)
class c = object val x = 1 val x = 2 end
[%%expect.error {|
File "_", line 1, characters 27-36:
Error: The instance variable x has multiple definitions in this object
|}]


class c = object method m = 1 method m = 2 end
[%%expect.error {|
File "_", line 1, characters 30-42:
Error: The method m has multiple definitions in this object
|}]


(* [val!] and [method!] override an inherited definition, so they need one. *)
class c = object val! x = 1 end
[%%expect.error {|
File "_", line 1, characters 17-27:
Error: The instance variable x has no previous definition
|}]


class c = object method! m = 1 end
[%%expect.error {|
File "_", line 1, characters 17-30:
Error: The method m has no previous definition
|}]


(* Overriding a method without [!] is warned about by warning 7. *)
class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
class d = object inherit c method m = 2 end [@@warning "+7"]
[%%expect.warn {|
File "_", line 1, characters 27-39:
Warning 7 [method-override]: the method m is overridden.
|}]
[%%expect.type {|
class d : object method m : int end
|}]


(* A virtual instance variable can be declared after an inherited concrete
   one. *)
class d = object val x = 1 end
[%%expect.type {|
class d : object val x : int end
|}]
class virtual c = object inherit d val virtual x : int end
[%%expect.type {|
class virtual c : object val x : int end
|}]


(* An inherited instance variable keeps its mutability and its type. *)
class c = object val x = 1 end
[%%expect.type {|
class c : object val x : int end
|}]
class d = object val mutable x = 2 inherit c end
[%%expect.error {|
File "_", line 1, characters 35-44:
Error: The instance variable is mutable; it cannot be redefined as immutable
|}]


class d = object val x = true inherit c end
[%%expect.error {|
File "_", line 1, characters 30-39:
Error: The instance variable x has type int but is expected to have type bool
|}]


(* The type of a method body must agree with its annotation. *)
class c = object method m : int = (fun x -> x) end
[%%expect.error {|
File "_", line 1, characters 34-46:
Error: This expression should not be a function, the expected type is int
|}]


(* The self type of a class type is an object type. *)
class type ct = object (int) end
[%%expect.error {|
File "_", line 1, characters 24-27:
Error: This pattern cannot match self: it only matches values of type int
|}]


(* Inheritance checks the number of type arguments, in classes and in class
   types. *)
class ['a] c = object end
[%%expect.type {|
class ['a] c : object  end
|}]
class d = object inherit [int, int] c end
[%%expect.error {|
File "_", line 1, characters 25-37:
Error: The class constructor c expects 1 type argument(s),
       but is here applied to 2 type argument(s)
|}]


class type ['a] ct = object end
[%%expect.type {|
class type ['a] ct = object  end
|}]
class type dt = object inherit ct end
[%%expect.error {|
File "_", line 1, characters 31-33:
Error: The class constructor ct expects 1 type argument(s),
       but is here applied to 0 type argument(s)
|}]


(* A value is not a class. *)
let f = 1
[%%expect.type {|
val f : int
|}]
class c = object inherit f end
[%%expect.error {|
File "_", line 1, characters 25-26:
Error: Unbound class f
|}]


(* Class parameters are monomorphic. *)
class c (x : 'a. 'a -> 'a) = object end
[%%expect.error {|
File "_", line 1, characters 9-25:
Error: Class parameters cannot be polymorphic
|}]


class c = fun (x : 'a. 'a) -> object end
[%%expect.error {|
File "_", line 1, characters 15-25:
Error: Class parameters cannot be polymorphic
|}]


(* Applying a class checks the labels of its arguments: labelled arguments can
   be given in any order, and optional ones with [?], but an argument must
   have the label of the next parameter. *)
class c ~x ?y () = object end
[%%expect.type {|
class c : x:'a -> ?y:'b -> unit -> object  end
|}]
class d = c ~y:1 ()
[%%expect.type {|
class d : x:'a -> c
|}]


class d = c ?y:(Some 1) ~x:1
[%%expect.type {|
class d : unit -> c
|}]


class c (_ : int) = object end
[%%expect.type {|
class c : int -> object  end
|}]
class d = c ~x:1
[%%expect.error {|
File "_", line 1, characters 15-16:
Error: This argument cannot be applied with label ~x
|}]


class c ~x:_ = object end
[%%expect.type {|
class c : x:'a -> object  end
|}]
class d = c ~y:1
[%%expect.error {|
File "_", line 1, characters 15-16:
Error: This argument cannot be applied with label ~y
|}]


class c = object end
[%%expect.type {|
class c : object  end
|}]
class d = c 1
[%%expect.error {|
File "_", line 1, characters 10-11:
Error: This class expression is not a class function, it cannot be applied
|}]


(* An unused self binding is warned about, by warning 26 if it is an alias
   and by warning 27 otherwise. *)
class c = object (_ as self) end [@@warning "+26"]
[%%expect.warn {|
File "_", line 1, characters 23-27:
Warning 26 [unused-var]: unused variable self.
|}]
[%%expect.type {|
class c : object  end
|}]


class c = object (self) end [@@warning "+27"]
[%%expect.warn {|
File "_", line 1, characters 17-23:
Warning 27 [unused-var-strict]: unused variable self.
|}]
[%%expect.type {|
class c : object  end
|}]

