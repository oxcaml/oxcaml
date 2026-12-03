(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/Tests.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* class ['a] c : unit -> object constraint 'a = int method f : 'a c end *)
(* and ['a] d : unit -> object constraint 'a = int method f : 'a c end *)

(* 'a free in class d *)
class ['a] c () = object
  method f (x : 'a) = ()
end and d () = object
  inherit ['a] c ()
end
[%%expect.error {|
File "_", lines 2-4, characters 4-3:
Error: Some type variables are unbound in this type:
         class d : unit -> object method f : 'a -> unit end
       The method f has type 'a -> unit where 'a is unbound
|}]
;;

(* Create instance #c *)
class virtual c () = object
end and ['a] d () = object
  constraint 'a = #c
  method f (x : #c) = (x#x : int)
end
[%%expect.type {|
class virtual c : unit -> object  end
and ['a] d :
  unit -> object constraint 'a = < x : int; .. > method f : 'a -> int end
|}]
;;

(* Self as parameter *)
class ['a] c (x : 'a) = object (self : 'b)
  constraint 'a = 'b
  method f = self
end
[%%expect.type {|
class ['a] c :
  'a -> object ('a) constraint 'a = < f : 'a; .. > method f : 'a end
|}]
;;

(* The class x should be virtual:  its methods f is undefined *)

(* Supplementary method g *)
class virtual c ((x : 'a): < f : int >) = object (_ : 'a) end
and virtual d x = object (_ : 'a)
  inherit c x
  method g = true
end
[%%expect.error {|
File "_", line 1, characters 49-57:
Error: This pattern cannot match self: it only matches values of type
       < f : int >
|}]
;;

(* Constraint not respected *)
class ['a] c () = object
  constraint 'a = int
  method f x = (x : bool c)
end
[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: The abbreviation c is used with parameter(s) bool 
       which are incompatible with constraint(s) int 
|}]
;;

(* Different constraints *)
class ['a, 'b] c () = object
  constraint 'a = int -> 'c
  constraint 'b = 'a * <x : 'b> * 'c * 'd
  method f (x : 'a) (y : 'b) = ()
end
[%%expect.type {|
class ['a, 'b] c :
  unit ->
  object
    constraint 'a = int -> 'c
    constraint 'b = 'a * < x : 'b > * 'c * 'd
    method f : 'a -> 'b -> unit
  end
|}]
;;

class c a = object val x = 1 val y = 1 val z = 1 val a = a end
[%%expect.type {|
class c : 'a -> object val a : 'a val x : int val y : int val z : int end
|}]
;;

class e () = object
  val x = 3
  inherit c 5
  val y = 3
  val t = 3
  inherit d 7
  val u = 3
  method x = x
  method y = y
  method z = z
  method t = t
  method u = u
  method a = a
  method b = b
end
[%%expect.error {|
File "_", line 5, characters 10-11:
Error: The class constructor d expects 1 type argument(s),
       but is here applied to 0 type argument(s)
|}]
[%%expect.warn {|
File "_", line 2, characters 2-13:
Warning 13 [instance-variable-override]: the following instance variables
  are overridden by the class c: x
File "_", line 3, characters 6-7:
Warning 13 [instance-variable-override]: the instance variable y is overridden.
|}]
;;

class virtual ['a] matrix (sz, init : int * 'a) = object
  val m = Array.make_matrix sz sz init
  method add (mtx : 'a matrix) = (mtx#m.(0).(0) : 'a)
end
[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: The abbreviation 'a matrix expands to type < add : 'a matrix -> 'a >
       but is used with type < m : 'a array array; .. >
|}]
;;

type 'a t
[%%expect.type {|
type 'a t
|}]
;;

fun (x : 'a t as 'a) -> ()
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: This alias is bound to type 'a t but is used as an instance of type 'a
       The type variable 'a occurs inside 'a t
|}];;
;;

class ['a] c () = object
  constraint 'a = < .. > -> unit
  method m = (fun x -> () : 'a)
end
[%%expect.type {|
class ['a] c :
  unit ->
  object constraint 'a = (< .. > as 'b) -> unit method m : 'b -> unit end
|}]
;;

(* Recursion (cf. PR#5291) *)
class a = let _ = new b in object end
and b = let _ = new a in object end
[%%expect.error {|
File "_", line 1, characters 10-37:
Error: This kind of recursive class expression is not allowed
|}]
;;

class a = object val x = 3 val y = x + 2 end
[%%expect.error {|
File "_", line 1, characters 35-36:
Error: The instance variable x cannot be accessed from the definition of
       another instance variable
|}]
;;

class a = object (self) val x = self#m method m = 3 end
[%%expect.error {|
File "_", line 1, characters 32-36:
Error: The self variable self cannot be accessed from the
       definition of an instance variable
|}]
;;

class a = object method m = 3 end
[%%expect.type {|
class a : object method m : int end
|}]
class b = object inherit a as super val x = super#m end
[%%expect.error {|
File "_", line 1, characters 44-49:
Error: The ancestor variable super cannot be accessed from
       the definition of an instance variable
|}]
;;

class [ 'a ] c = object (_ : 'a) end
[%%expect.type {|
class ['a] c : object ('a) constraint 'a = < .. > end
|}]
let o = object
    method m = 1
    inherit [ < m : int > ] c
  end
[%%expect.error {|
File "_", line 2, characters 14-25:
Error: The type parameter < m : int >
       does not meet its constraint: it should be < .. >
       Self type cannot be unified with a closed object type
|}]
;;

class type [ 'a ] d = object method a : 'a method b : 'a end
[%%expect.type {|
class type ['a] d = object method a : 'a method b : 'a end
|}]
class c : ['a] d = object (self) method a = 1 method b = assert false end
[%%expect.error {|
File "_", line 1, characters 19-73:
Error: The class type object method a : int method b : 'a end
       is not matched by the class type ['_a] d
       The class type object method a : int method b : 'a end
       is not matched by the class type
         object method a : 'a method b : 'a end
       The method a has type int but is expected to have type 'a
       Type int is not compatible with type 'a
|}]
;;

class type ['a] ct = object ('a) end
[%%expect.type {|
class type ['a] ct = object ('a) constraint 'a = < .. > end
|}]
class c : [ < a : int; ..> ] ct = object method a = 3 end
[%%expect.error {|
File "_", line 1, characters 10-31:
Error: This non-virtual class has undeclared virtual methods.
       The following methods were not declared : a
|}]
;;

class virtual c : [ < a : int; ..> ] ct = object method a = 3 end
[%%expect.type {|
class virtual c : object method virtual a : int end
|}]
;;

(* Shadowing/overriding methods in class types *)
class type c = object
  val x : int
  val x : float
end
[%%expect.type {|
class type c = object val x : float end
|}]
;;

class foo =
  object
    method private f (b : bool) = b
    inherit object
      method f (b : bool) = b
    end
  end
[%%expect.type {|
class foo : object method f : bool -> bool end
|}]
let _ = (new foo)#f true
[%%expect.type {|

|}]
;;

class c : object
    method virtual m : int
end = object
    method m = 9
  end
[%%expect.error {|
File "_", lines 1-2, characters 10-3:
Error: This non-virtual class type has virtual methods.
       The following methods are virtual : m
|}]
;;
