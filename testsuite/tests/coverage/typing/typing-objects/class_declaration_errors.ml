(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_declaration_errors.ml, an expect test. *)

(* Uninterpreted extension nodes are errors in class types and class
   expressions, and in their bodies. *)
class type ct = [%ext]
[%%expect.error {|
File "_", line 1, characters 18-21:
Error: Uninterpreted extension 'ext'.
|}]


class type ct = object [%%ext] end
[%%expect.error {|
File "_", line 1, characters 26-29:
Error: Uninterpreted extension 'ext'.
|}]


class c = [%ext]
[%%expect.error {|
File "_", line 1, characters 12-15:
Error: Uninterpreted extension 'ext'.
|}]


class c = object [%%ext] end
[%%expect.error {|
File "_", line 1, characters 20-23:
Error: Uninterpreted extension 'ext'.
|}]


(* A virtual instance variable declared after a concrete one has the same
   type and mutability. *)
class virtual c = object val x = 1 val virtual x : bool end
[%%expect.error {|
File "_", line 1, characters 35-55:
Error: The instance variable x has type bool but is expected to have type int
|}]


class virtual d = object val x = 1 end
[%%expect.type {|
class virtual d : object val x : int end
|}]
class virtual c = object inherit d val virtual mutable x : int end
[%%expect.error {|
File "_", line 1, characters 35-62:
Error: The instance variable is immutable; it cannot be redefined as mutable
|}]


(* A class can't inherit from itself. *)
class c = object inherit c end
[%%expect.error {|
File "_", line 1, characters 25-26:
Error: The class c is not yet completely defined
|}]


(* Optional class parameters with defaults are monomorphic too. *)
class c ?(x : 'a. 'a -> 'a = fun x -> x) () = object end
[%%expect.error {|
File "_", line 1, characters 10-26:
Error: Class parameters cannot be polymorphic
|}]


(* Class parameters are distinct. *)
class ['a, 'a] c = object end
[%%expect.error {|
File "_", line 1, characters 11-13:
Error: A type parameter occurs several times
|}]


(* Only virtual classes have virtual fields. *)
class c = object val virtual x : int end
[%%expect.error {|
File "_", line 1, characters 10-40:
Error: This non-virtual class has virtual variables.
       The following variables are virtual : x
|}]


class c = object val virtual x : int method virtual m : int end
[%%expect.error {|
File "_", line 1, characters 10-63:
Error: This non-virtual class has virtual methods and variables.
       The following methods and variables are virtual : m x
|}]


(* The types of classes are generalizable. *)
class c = let r = ref [] and s = ref [] in object method m = r method n = s end
[%%expect.error {|
File "_", line 1, characters 0-79:
Error: The type of this class,
       class c :
         object method m : '_weak1 list ref method n : '_weak2 list ref end,
       contains the non-generalizable type variable(s): '_weak1, '_weak2.
       (see manual section 6.1.2)
|}]


(* Classes in signatures can have optional parameters. *)
module type S = sig class c : ?x:int -> unit -> object end end
[%%expect.type {|
module type S = sig class c : ?x:int -> unit -> object  end end
|}]


(* The class types of recursive modules are checked for references to the
   classes being defined, through class functions and local opens. *)
module rec M : sig
  class c : int -> object end
  class type ct = let open List in object end
end = struct
  class c (_ : int) = object end
  class type ct = object end
end
[%%expect.type {|
module rec M :
  sig class c : int -> object  end class type ct = object  end end
|}]


module rec M : sig class type ct = [%ext] end = struct
  class type ct = object end
end
[%%expect.error {|
File "_", line 1, characters 37-40:
Error: Uninterpreted extension 'ext'.
|}]


(* Self can be coerced to the type of its class, unless self occurs
   contravariantly in it. *)
class c = object (self) method m = (self :> c) end
[%%expect.type {|
class c : object method m : c end
|}]


(* CR-someday: the last line of this message is not indented. *)
class c = object (self : 'a) method m = (self :> c) method n (x : 'a) = () end
[%%expect.error {|
File "_", line 1, characters 40-51:
Error: The type of self cannot be coerced to the type of the current class:
       < m : c; n : c -> unit >.
Some occurrences are contravariant
|}]


(* A class function can't be inherited from. *)
class c (x : int) = object end
[%%expect.type {|
class c : int -> object  end
|}]
class d = object inherit c end
[%%expect.error {|
File "_", line 1, characters 17-26:
Error: This class expression is not a class structure; it has type int -> c
|}]


(* Passing an optional argument to a non-optional parameter is warned about. *)
class c ~x () = object end
[%%expect.type {|
class c : x:'a -> unit -> object  end
|}]
class d = c ?x:(Some 1) ()
[%%expect.warn {|
File "_", line 1, characters 15-23:
Warning 43 [nonoptional-label]: the label x is not optional.
|}]
[%%expect.type {|
class d : c
|}]

