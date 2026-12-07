(* TEST
 oxpect;
*)

(* Subtyping is "syntactic" *)
fun (x : < x : int >) y z -> (y :> 'a), (x :> 'a), (z :> 'a);;
[%%expect.type {|
- : < x : int > ->
    (< x : int > -> < x : int > -> < x : int > * < x : int > * < x : int >) @ local
|}];;
(* - : (< x : int > as 'a) -> 'a -> 'a * 'a = <fun> *)

(* Quirks of class typing.  *)
class ['a] c () = object
  method f = (new c (): int c)
end and ['a] d () = object
  inherit ['a] c ()
end;;
[%%expect.type {|
class ['a] c : unit -> object constraint 'a = int method f : int c end
and ['a] d : unit -> object constraint 'a = int method f : 'a c end
|}];;
(* class ['a] c : unit -> object constraint 'a = int method f : 'a c end *)
(* and ['a] d : unit -> object constraint 'a = int method f : 'a c end *)

(* 'a free in class d *)
class ['a] c () = object
  method f (x : 'a) = ()
end and d () = object
  inherit ['a] c ()
end;;
[%%expect.error {|
File "_", lines 2-4, characters 4-3:
Error: Some type variables are unbound in this type:
         class d : unit -> object method f : 'a -> unit end
       The method f has type 'a -> unit where 'a is unbound
|}]
[%%expect.type {|
|}];;

(* Create instance #c *)
class virtual c () = object
end and ['a] d () = object
  constraint 'a = #c
  method f (x : #c) = (x#x : int)
end;;
[%%expect.type {|
class virtual c : unit -> object  end
and ['a] d :
  unit -> object constraint 'a = < x : int; .. > method f : 'a -> int end
|}];;
(* class virtual c : unit -> object  end *)
(* and ['a] d : *)
(*  unit -> object constraint 'a = < x : int; .. > method f : 'a -> int end *)

class ['a] c () = object
  constraint 'a = int
end and ['a] d () = object
  constraint 'a = 'b #c
end;;
[%%expect.type {|
class ['a] c : unit -> object constraint 'a = int end
and ['a] d : unit -> object constraint 'a = int #c end
|}];;
(* class ['a] c : unit -> object constraint 'a = int end
   and ['a] d : unit -> object constraint 'a = int #c end *)
(* Class type constraint *)
module F(X:sig type t end) = struct
  class type ['a] c = object
    method m: 'a -> X.t
  end
end
class ['a] c = object
  constraint 'a = 'a #F(Int).c
end
[%%expect.type {|
class ['a] c : object constraint 'a = < m : 'a -> Int.t; .. > end
|}]

(* Self as parameter *)
class ['a] c (x : 'a) = object (self : 'b)
  constraint 'a = 'b
  method f = self
end;;
[%%expect.type {|
class ['a] c :
  'a -> object ('a) constraint 'a = < f : 'a; .. > method f : 'a end
|}];;
new c;;
[%%expect.type {|
- : ('a c as 'a) -> 'a
|}];;
(* class ['a] c :
  'a -> object ('a) constraint 'a = < f : 'a; .. > method f : 'a end *)
(* - : ('a c as 'a) -> 'a = <fun> *)

class x () = object
  method virtual f : int
end;;
[%%expect.error {|
File "_", lines 1-2, characters 13-3:
Error: This non-virtual class has virtual methods.
       The following methods are virtual : f
|}]
[%%expect.type {|
|}];;
(* The class x should be virtual:  its methods f is undefined *)

(* Supplementary method g *)
class virtual c ((x : 'a): < f : int >) = object (_ : 'a) end
and virtual d x = object (_ : 'a)
  inherit c x
  method g = true
end;;
[%%expect.error {|
File "_", line 1, characters 49-57:
Error: This pattern cannot match self: it only matches values of type
       < f : int >
|}]
[%%expect.type {|
|}];;

(* Constraint not respected *)
class ['a] c () = object
  constraint 'a = int
  method f x = (x : bool c)
end;;
[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: The abbreviation c is used with parameter(s) bool 
       which are incompatible with constraint(s) int 
|}]
[%%expect.type {|
|}];;

(* Different constraints *)
class ['a, 'b] c () = object
  constraint 'a = int -> 'c
  constraint 'b = 'a * <x : 'b> * 'c * 'd
  method f (x : 'a) (y : 'b) = ()
end;;
[%%expect.type {|
class ['a, 'b] c :
  unit ->
  object
    constraint 'a = int -> 'c
    constraint 'b = 'a * < x : 'b > * 'c * 'd
    method f : 'a -> 'b -> unit
  end
|}];;
class ['a, 'b] d () = object
  inherit ['a, 'b] c ()
end;;
[%%expect.type {|
class ['a, 'b] d :
  unit ->
  object
    constraint 'a = int -> 'd
    constraint 'b = 'a * (< x : 'b > as 'c) * 'd * 'e
    method f : (int -> 'd) -> (int -> 'd) * 'c * 'd * 'e -> unit
  end
|}];;

(* Non-generic constraint *)
let x = ref [];;
[%%expect.type {|
val x : '_weak1 list ref
|}];;
class ['a] c () = object
  method f = (x : 'a)
end;;
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: The type of this class,
       class ['a] c :
         unit -> object constraint 'a = '_weak1 list ref method f : 'a end,
       contains the non-generalizable type variable(s): '_weak1.
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}];;

(* Abbreviations *)
type 'a c = <f : 'a c; g : 'a d>
and 'a d = <f : int c>;;
[%%expect.error {|
File "_", line 1, characters 0-32:
Error: This recursive type is not regular.
       The type constructor c is defined as
         type 'a c
       but it is used as
         int c
       after the following expansion(s):
         < f : 'a c; g : 'a d > contains 'a d,
         'a d = < f : int c >,
         < f : int c > contains int c
       All uses need to match the definition for the recursive type to be regular.
|}]
[%%expect.type {|
|}];;
type 'a c = <f : 'a c; g : 'a d>
and 'a d = <f : 'a c>;;
[%%expect.type {|
type 'a c = < f : 'a c; g : 'a d >
and 'a d = < f : 'a c >
|}];;
type 'a c = <f : 'a c>
and 'a d = <f : int c>;;
[%%expect.type {|
type 'a c = < f : 'a c >
and 'a d = < f : int c >
|}];;
type 'a u = < x : 'a>
and 'a t = 'a t u;;
[%%expect.error {|
File "_", line 1, characters 0-17:
Error: The type abbreviation t is cyclic:
         'a t u contains 'a t,
         'a t = 'a t u,
         'a t u contains 'a t
|}]
[%%expect.type {|
|}];; (* fails since 4.04 *)
type 'a u = 'a
and 'a t = 'a t u;;
[%%expect.error {|
File "_", line 1, characters 0-17:
Error: The type abbreviation t is cyclic:
         'a t = 'a t u,
         'a t u = 'a t
|}]
[%%expect.type {|
|}];;
type 'a u = 'a;;
[%%expect.type {|
type 'a u = 'a
|}];;
type t = t u * t u;;
[%%expect.error {|
File "_", line 1, characters 0-18:
Error: The type abbreviation t is cyclic:
         t = t u * t u,
         t u * t u contains t u,
         t u = t
|}]
[%%expect.type {|
|}];;

type t = <x : 'a> as 'a;;
[%%expect.type {|
type t = < x : 'a > as 'a
|}];;
type 'a u = 'a;;
[%%expect.type {|
type 'a u = 'a
|}];;
fun (x : t) (y : 'a u) -> x = y;;
[%%expect.type {|
- : t -> (t u -> bool) @ local
|}];;
fun (x : t) (y : 'a u) -> y = x;;
[%%expect.type {|
- : t -> (t u -> bool) @ local
|}];;
(* - : t -> t u -> bool = <fun> *)

(* Modules *)
module M =
  struct
    class ['a, 'b] c (x: int) (y: 'b) = object
      constraint 'a = int -> bool
      val x : float list = []
      val y = y
      method f (x : 'a) = ()
      method g = y
    end
  end;;
[%%expect.type {|
module M :
  sig
    class ['a, 'b] c :
      int ->
      'b ->
      object
        constraint 'a = int -> bool
        val x : float list
        val y : 'b
        method f : 'a -> unit
        method g : 'b
      end
  end
|}];;
module M' = (M :
  sig
     class virtual ['a, 'b] c : int -> 'b -> object
       constraint 'a = int -> bool
       val x : float list
       val y : 'b
       method f : 'a -> unit
       method g : 'b
     end
   end);;
[%%expect.type {|
module M' :
  sig
    class virtual ['a, 'b] c :
      int ->
      'b ->
      object
        constraint 'a = int -> bool
        val x : float list
        val y : 'b
        method f : 'a -> unit
        method g : 'b
      end
  end
|}];;
class ['a, 'b] d () y = object inherit ['a, 'b] M.c 7 y end;;
[%%expect.type {|
class ['a, 'b] d :
  unit ->
  'b ->
  object
    constraint 'a = int -> bool
    val x : float list
    val y : 'b
    method f : (int -> bool) -> unit
    method g : 'b
  end
|}];;
class ['a, 'b] e () y = object inherit ['a, 'b] M'.c 1 y end;;
[%%expect.type {|
class ['a, 'b] e :
  unit ->
  'b ->
  object
    constraint 'a = int -> bool
    val x : float list
    val y : 'b
    method f : (int -> bool) -> unit
    method g : 'b
  end
|}];;
(new M.c 3 "a")#g;;
[%%expect.type {|
- : string
|}];;
(new d () 10)#g;;
[%%expect.type {|
- : int
|}];;
(new e () 7.1)#g;;
[%%expect.type {|
- : float
|}];;
open M;;
[%%expect.type {|
|}];;
(new c 5 true)#g;;
[%%expect.error {|
File "_", line 1, characters 1-13:
Error: This function has type
         unit -> (int -> 'a, (int -> 'a) * < x : 'b > * 'a * 'c as 'b) c/2
       It is applied to too many arguments
File "_", line 1, characters 9-13:
  This extra argument is not expected.
|}]
[%%expect.type {|
|}];;

(* #cl when cl is closed *)
module M = struct class ['a] c () = object method f (x : 'a) = () end end;;
[%%expect.type {|
module M : sig class ['a] c : unit -> object method f : 'a -> unit end end
|}];;
module M' =
  (M : sig class ['a] c : unit -> object method f : 'a -> unit end end);;
[%%expect.type {|
module M' : sig class ['a] c : unit -> object method f : 'a -> unit end end
|}];;
fun x -> (x :> 'a #M.c);;
[%%expect.type {|
- : ('a #M.c as 'b) -> 'b
|}];;
fun x -> (x :> 'a #M'.c);;
[%%expect.type {|
- : ('a #M'.c as 'b) -> 'b
|}];;
class ['a] c (x : 'b #c) = object end;;
[%%expect.type {|
class ['a] c : 'a #c -> object  end
|}];;
class ['a] c (x : 'b #c) = object end;;
[%%expect.type {|
class ['a] c : 'a #c -> object  end
|}];;

(* Computation order *)
class c () = object method f = 1 end and d () = object method f = 2 end;;
[%%expect.type {|
class c : unit -> object method f : int end
and d : unit -> object method f : int end
|}];;
class e () = object inherit c () inherit d () end;;
[%%expect.type {|
class e : unit -> object method f : int end
|}];;
(new e ())#f;;
[%%expect.type {|
- : int
|}];;
class c () = object val x = - true val y = -. () end;;
[%%expect.error {|
File "_", line 1, characters 30-34:
Error: The constructor true has type bool
       but an expression was expected of type int
|}]
[%%expect.type {|
|}];;

class c () = object method f = 1 method g = 1 method h = 1 end;;
[%%expect.type {|
class c : unit -> object method f : int method g : int method h : int end
|}];;
class d () = object method h = 2 method i = 2 method j = 2 end;;
[%%expect.type {|
class d : unit -> object method h : int method i : int method j : int end
|}];;
class e () = object
  method f = 3
  inherit c ()
  method g = 3
  method i = 3
  inherit d ()
  method j = 3
end;;
[%%expect.type {|
class e :
  unit ->
  object
    method f : int
    method g : int
    method h : int
    method i : int
    method j : int
  end
|}];;
let e = new e ();;
[%%expect.type {|
val e : e
|}];;
e#f, e#g, e#h, e#i, e#j;;
[%%expect.type {|
- : int * int * int * int * int
|}];;

class c a = object val x = 1 val y = 1 val z = 1 val a = a end;;
[%%expect.type {|
class c : 'a -> object val a : 'a val x : int val y : int val z : int end
|}];;
class d b = object val z = 2 val t = 2 val u = 2 val b = b end;;
[%%expect.type {|
class d : 'a -> object val b : 'a val t : int val u : int val z : int end
|}];;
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
end;;
[%%expect.warn {|
File "_", line 2, characters 2-13:
Warning 13 [instance-variable-override]: the following instance variables
  are overridden by the class c: x
File "_", line 3, characters 6-7:
Warning 13 [instance-variable-override]: the instance variable y is overridden.
File "_", line 5, characters 2-13:
Warning 13 [instance-variable-override]: the following instance variables
  are overridden by the class d: t z
File "_", line 6, characters 6-7:
Warning 13 [instance-variable-override]: the instance variable u is overridden.
|}]
[%%expect.type {|
class e :
  unit ->
  object
    val a : int
    val b : int
    val t : int
    val u : int
    val x : int
    val y : int
    val z : int
    method a : int
    method b : int
    method t : int
    method u : int
    method x : int
    method y : int
    method z : int
  end
|}];;
let e = new e ();;
[%%expect.type {|
val e : e
|}];;
e#x, e#y, e#z, e#t, e#u, e#a, e#b;;
[%%expect.type {|
- : int * int * int * int * int * int * int
|}];;

class c (x : int) (y : int) = object
  val x = x
  val y = y
  method x = x
  method y = y
end;;
[%%expect.type {|
class c :
  int ->
  int -> object val x : int val y : int method x : int method y : int end
|}];;
class d x y = object inherit c x y end;;
[%%expect.type {|
class d :
  int ->
  int -> object val x : int val y : int method x : int method y : int end
|}];;
let c = new c 1 2 in c#x, c#y;;
[%%expect.type {|
- : int * int
|}];;
let d = new d 1 2 in d#x, d#y;;
[%%expect.type {|
- : int * int
|}];;

(* Parameters which does not appear in the object type *)
class ['a] c (x : 'a) = object end;;
[%%expect.type {|
class ['a] c : 'a -> object  end
|}];;
new c;;
[%%expect.type {|
- : 'a -> 'a c
|}];;

(* Private variables *)
(*
module type M = sig
  class c : unit -> object val x : int end
  class d : unit -> object inherit c val private x : int val x : bool end
end;;
[%%expect{|
foo
|}];;
class c (x : int) =
  val private mutable x = x
  method get = x
  method set y = x <- y
end;;
[%%expect{|
foo
|}];;
let c = new c 5;;
[%%expect{|
foo
|}];;
c#get;;
[%%expect{|
foo
|}];;
c#set 7; c#get;;
[%%expect{|
foo
|}];;


class c () = val x = 1 val y = 1 method c = x end;;
[%%expect{|
foo
|}];;
class d () = inherit c () val private x method d = x end;;
[%%expect{|
foo
|}];;
class e () =
  val x = 2 val y = 2 inherit d () method x = x method y = y
end;;
[%%expect{|
foo
|}];;
let e = new e () in e#x, e#y, e#c, e#d;;
[%%expect{|
foo
|}];;
*)

(* Forgotten variables in interfaces *)
module M :
  sig
    class c : unit -> object
      method xc : int
    end
  end =
  struct
    class c () = object
      val x = 1
      method xc = x
    end
  end;;
[%%expect.type {|
module M : sig class c : unit -> object method xc : int end end
|}];;
class d () = object
  val x = 2
  method xd = x
  inherit M.c ()
end;;
[%%expect.type {|
class d : unit -> object val x : int method xc : int method xd : int end
|}];;
let d = new d () in d#xc, d#xd;;
[%%expect.type {|
- : int * int
|}];;

class virtual ['a] matrix (sz, init : int * 'a) = object
  val m = Array.make_matrix sz sz init
  method add (mtx : 'a matrix) = (mtx#m.(0).(0) : 'a)
end;;
[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: The abbreviation 'a matrix expands to type < add : 'a matrix -> 'a >
       but is used with type < m : 'a array array; .. >
|}]
[%%expect.type {|
|}];;

class c () = object method m = new c () end;;
[%%expect.type {|
class c : unit -> object method m : c end
|}];;
(new c ())#m;;
[%%expect.type {|
- : c
|}];;
module M = struct class c () = object method m = new c () end end;;
[%%expect.type {|
module M : sig class c : unit -> object method m : c end end
|}];;
(new M.c ())#m;;
[%%expect.type {|
- : M.c
|}];;

type uu = A of int | B of (<leq: 'a> as 'a);;
[%%expect.type {|
type uu = A of int | B of (< leq : 'a > as 'a)
|}];;

class virtual c () = object (_ : 'a) method virtual m : 'a end;;
[%%expect.type {|
class virtual c : unit -> object ('a) method virtual m : 'a end
|}];;
module S = (struct
  let f (x : #c) = x
end : sig
  val f : (#c as 'a) -> 'a
end);;
[%%expect.type {|
module S : sig val f : (#c as 'a) -> 'a end
|}];;
module S = (struct
  let f (x : #c) = x
end : sig
  val f : #c -> #c
end);;
[%%expect.error {|
File "_", lines 1-2, characters 12-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : (#c as 'a) -> 'a end
       is not included in
         sig val f : #c -> #c end
       Values do not match:
         val f : (#c as 'a) -> 'a
       is not included in
         val f : #c -> #c
       The type (#c as 'a) -> 'a is not compatible with the type #c -> #c
       Type #c as 'a = < m : 'a; .. > is not compatible with type
         #c as 'b = < m : 'b; .. >
       Type 'a is not compatible with type 'b
       File "<phrase_73>", line 3, characters 2-18: Expected declaration
       File "<phrase_73>", line 1, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

module M = struct type t = int class t () = object end end;;
[%%expect.error {|
File "_", line 1, characters 37-38:
Error: Multiple definition of the type name t.
       Names must be unique in a given structure or signature.
|}]
[%%expect.type {|
|}];;

fun x -> (x :> < m : 'a -> 'a > as 'a);;
[%%expect.type {|
- : < m : (< m : 'a -> 'a > as 'a) -> 'a; .. > -> 'a
|}];;

fun x -> (x : int -> bool :> 'a -> 'a);;
[%%expect.error {|
File "_", line 1, characters 9-38:
Error: Type int -> bool is not a subtype of int -> int
       Type bool is not a subtype of int
|}]
[%%expect.type {|
|}];;
fun x -> (x : int -> bool :> int -> int);;
[%%expect.error {|
File "_", line 1, characters 9-40:
Error: Type int -> bool is not a subtype of int -> int
       Type bool is not a subtype of int
|}]
[%%expect.type {|
|}];;
fun x -> (x : < > :> < .. >);;
[%%expect.type {|
- : <  > -> <  >
|}];;
fun x -> (x : < .. > :> < >);;
[%%expect.type {|
- : < .. > -> <  >
|}];;

let x = ref [];;
[%%expect.type {|
val x : < m : int > list ref
|}];;
module F(X : sig end) =
  struct type t = int let _ = (x : < m : t> list ref) end;;
[%%expect.type {|
module F : functor (X : sig end) -> sig type t = int end
|}];;
x;;
[%%expect.type {|
- : < m : int > list ref
|}];;

type 'a t;;
[%%expect.type {|
type 'a t
|}];;
fun (x : 'a t as 'a) -> ();;
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: This alias is bound to type 'a t but is used as an instance of type 'a
       The type variable 'a occurs inside 'a t
|}]
[%%expect.type {|
|}];;
fun (x : 'a t) -> (x : 'a); ();;
[%%expect.error {|
File "_", line 1, characters 19-20:
Error: The value x has type 'a t but an expression was expected of type 'a
       The type variable 'a occurs inside 'a t
|}]
[%%expect.type {|
|}];;
fun ((x : 'a) | (x : 'a t)) -> ();;
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This type 'a t should be an instance of type 'a
       The type variable 'a occurs inside 'a t
|}]
[%%expect.type {|
|}];;
fun ((x : 'a) | (x : 'a t)) -> ();;
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This type 'a t should be an instance of type 'a
       The type variable 'a occurs inside 'a t
|}]
[%%expect.type {|
|}];;
fun ((x : 'a) | (x : 'a t)) -> ();;
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This type 'a t should be an instance of type 'a
       The type variable 'a occurs inside 'a t
|}]
[%%expect.type {|
|}];;
type 'a t = < x : 'a >;;
[%%expect.type {|
type 'a t = < x : 'a >
|}];;
fun (x : 'a t as 'a) -> ();;
[%%expect.type {|
- : ('a t as 'a) -> unit
|}];;
fun (x : 'a t) -> (x : 'a); ();;
[%%expect.warn {|
File "_", line 1, characters 18-26:
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.type {|
- : ('a t as 'a) t -> unit
|}];;
fun ((x : 'a) | (x : 'a t)) -> ();;
[%%expect.warn {|
File "_", line 1, characters 17-18:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
- : ('a t as 'a) -> unit
|}];;

class ['a] c () = object
  constraint 'a = < .. > -> unit
  method m = (fun x -> () : 'a)
end;;
[%%expect.type {|
class ['a] c :
  unit ->
  object constraint 'a = (< .. > as 'b) -> unit method m : 'b -> unit end
|}];;
class ['a] c () = object
  constraint 'a = unit -> < .. >
  method m (f : 'a) = f ()
end;;
[%%expect.type {|
class ['a] c :
  unit ->
  object constraint 'a = unit -> (< .. > as 'b) method m : 'a -> 'b end
|}];;

class c () = object (self)
  method private m = 1
  method n = self#m
end;;
[%%expect.type {|
class c : unit -> object method private m : int method n : int end
|}];;

class d () = object (self)
  inherit c ()
  method o = self#m
end;;
[%%expect.type {|
class d :
  unit -> object method private m : int method n : int method o : int end
|}];;

let x = new d () in x#n, x#o;;
[%%expect.type {|
- : int * int
|}];;

class c () = object method virtual m : int method private m = 1 end;;
[%%expect.type {|
class c : unit -> object method m : int end
|}];;

(* Recursion (cf. PR#5291) *)

class a = let _ = new b in object end
and b = let _ = new a in object end;;
[%%expect.error {|
File "_", line 1, characters 10-37:
Error: This kind of recursive class expression is not allowed
|}]
[%%expect.type {|
|}];;

class a = let _ = new a in object end;;
[%%expect.error {|
File "_", line 1, characters 10-37:
Error: This kind of recursive class expression is not allowed
|}]
[%%expect.type {|
|}];;

(* More tests about recursion in class declarations *)
class a = let _x() = new a in object end;;
[%%expect.type {|
class a : object  end
|}];;

class a = object end
and b = let _x() = new a in object end;;
[%%expect.type {|
class a : object  end
and b : object  end
|}];;

class a = let x() = new a in let y = x() in object end;;
[%%expect.error {|
File "_", line 1, characters 10-54:
Error: This kind of recursive class expression is not allowed
|}]
[%%expect.warn {|
File "_", line 1, characters 33-34:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.type {|
|}];;

class a = object end
and b = let x() = new a in let y = x() in object end;;
[%%expect.error {|
File "_", line 1, characters 8-52:
Error: This kind of recursive class expression is not allowed
|}]
[%%expect.warn {|
File "_", line 1, characters 31-32:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.type {|
|}];;

class a = object val x = 3 val y = x + 2 end;;
[%%expect.error {|
File "_", line 1, characters 35-36:
Error: The instance variable x cannot be accessed from the definition of
       another instance variable
|}]
[%%expect.type {|
|}];;

class a = object (self) val x = self#m method m = 3 end;;
[%%expect.error {|
File "_", line 1, characters 32-36:
Error: The self variable self cannot be accessed from the
       definition of an instance variable
|}]
[%%expect.type {|
|}];;

class a = object method m = 3 end
class b = object inherit a as super val x = super#m end;;
[%%expect.error {|
File "_", line 1, characters 44-49:
Error: The ancestor variable super cannot be accessed from
       the definition of an instance variable
|}]
[%%expect.type {|
|}];;

(* Some more tests of class idiosyncrasies *)

class c = object method private m = 3 end
  and d = object method o = object inherit c end end;;
[%%expect.type {|
class c : object method private m : int end
and d : object method o : c end
|}];;

class c = object(_ : 'self)
  method o = object(_ : 'self) method o = assert false end
end;;
[%%expect.error {|
File "_", line 1, characters 13-58:
Error: Cannot close type of object literal: < o : '_weak3; .. > as '_weak2
       it has been unified with the self type of a class that is not yet
       completely defined.
|}]
[%%expect.type {|
|}];;

class c = object
    method m = 1
    inherit object (self)
      method n = self#m
    end
  end;;
[%%expect.warn {|
File "_", line 3, characters 17-23:
Warning 17 [undeclared-virtual-method]: the virtual method m is not declared.
|}]
[%%expect.type {|
class c : object method m : int method n : int end
|}];;

class virtual c = object (self : 'c)
  constraint 'c = < f : int; .. >
end
[%%expect.type {|
class virtual c : object method virtual f : int end
|}];;

class virtual c = object (self : 'c)
  constraint 'c = < f : int; .. >
  method g = self # f
end
[%%expect.type {|
class virtual c : object method virtual f : int method g : int end
|}];;

class [ 'a ] c = object (_ : 'a) end;;
let o = object
    method m = 1
    inherit [ < m : int > ] c
  end;;
[%%expect.error {|
File "_", line 2, characters 14-25:
Error: The type parameter < m : int >
       does not meet its constraint: it should be < .. >
       Self type cannot be unified with a closed object type
|}]
[%%expect.type {|
|}];;

class type [ 'a ] d = object method a : 'a method b : 'a end
class c : ['a] d = object (self) method a = 1 method b = assert false end;;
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
[%%expect.type {|
|}];;

class type ['a] ct = object ('a) end
class c : [ < a : int; ..> ] ct = object method a = 3 end;;
[%%expect.error {|
File "_", line 1, characters 10-31:
Error: This non-virtual class has undeclared virtual methods.
       The following methods were not declared : a
|}]
[%%expect.type {|
|}];;

class virtual c : [ < a : int; ..> ] ct = object method a = 3 end;;
[%%expect.type {|
class virtual c : object method virtual a : int end
|}];;

class c : object
  method m : < m : 'a > as 'a
  end = object (self)
  method m = self
end;;
[%%expect.error {|
File "_", lines 2-4, characters 8-3:
Error: The class type object ('a) method m : < m : 'a; .. > as 'a end
       is not matched by the class type
         object method m : < m : 'a > as 'a end
       The method m has type < m : 'a; .. > as 'a
       but is expected to have type < m : 'b > as 'b
       Type 'a is not compatible with type <  >
|}]
[%%expect.type {|
|}];;

class c :
  object
    method foo : < foo : int; .. > -> < foo : int> -> unit
  end =
  object
    method foo : 'a. (< foo : int; .. > as 'a) -> 'a -> unit = assert false
  end;;
[%%expect.error {|
File "_", lines 4-6, characters 2-5:
Error: The class type
         object method foo : (< foo : int; .. > as 'a) -> 'a -> unit end
       is not matched by the class type
         object method foo : < foo : int; .. > -> < foo : int > -> unit end
       The method foo has type 'a. (< foo : int; .. > as 'a) -> 'a -> unit
       but is expected to have type
         'b. (< foo : int; .. > as 'b) -> < foo : int > -> unit
       Type 'c is not compatible with type <  >
|}]
[%%expect.type {|
|}];;


class c = (fun x -> object(_:'foo) end) 3;;
[%%expect.type {|
class c : object  end
|}];;

class virtual c =
  ((fun (x : 'self -> unit) -> object(_:'self) end) (fun (_ : < a : int; .. >) -> ())
   : object method virtual a : int end)
[%%expect.type {|
class virtual c : object method virtual a : int end
|}];;

class c = object
  val x = 3
  method o = {< x = 4; y = 5 >}
  val y = 4
end;;
[%%expect.type {|
class c : object ('a) val x : int val y : int method o : 'a end
|}];;

class c : object('self) method m : < m : 'a; x : int; ..> -> unit as 'a end =
    object (_ : 'self) method m (_ : 'self) = () end;;
[%%expect.error {|
File "_", line 1, characters 4-52:
Error: The class type
         object ('a) method m : (< m : 'a -> unit; .. > as 'a) -> unit end
       is not matched by the class type
         object method m : < m : 'a; x : int; .. > -> unit as 'a end
       The method m has type (< m : 'a -> unit; .. > as 'a) -> unit
       but is expected to have type
         'b. (< m : 'c; x : int; .. > as 'b) -> unit as 'c
       Type 'a is not compatible with type < x : int; .. >
|}]
[%%expect.type {|
|}];;

let is_empty (x : < >) = ()
class c = object (self) method private foo = is_empty self end;;
[%%expect.error {|
File "_", line 1, characters 54-58:
Error: The value self has type < .. > but an expression was expected of type
         <  >
       Self type cannot be unified with a closed object type
|}]
[%%expect.type {|
|}];;

(* Warnings about private methods implicitly made public *)
let has_foo (x : < foo : 'a; .. >) = ()

class c = object (self) method private foo = 5 initializer has_foo self end;;
[%%expect.warn {|
File "_", line 1, characters 10-75:
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: foo.
|}]
[%%expect.type {|
class c : object method foo : int end
|}];;

class type c = object(< foo : 'a; ..>) method private foo : int end;;
[%%expect.type {|
class type c = object method foo : int end
|}];;

class ['a] p = object (_ : 'a) method private foo = 5 end;;
class c = [ < foo : int; .. > ] p;;
[%%expect.type {|
class c : object method foo : int end
|}];;

(* Errors for undefined methods *)

class c = object method virtual foo : int end;;
[%%expect.error {|
File "_", line 1, characters 10-45:
Error: This non-virtual class has virtual methods.
       The following methods are virtual : foo
|}]
[%%expect.type {|
|}];;

class type ct = object method virtual foo : int end;;
[%%expect.error {|
File "_", line 1, characters 16-51:
Error: This non-virtual class type has virtual methods.
       The following methods are virtual : foo
|}]
[%%expect.type {|
|}];;

let o = object method virtual foo : int end;;
[%%expect.error {|
File "_", line 1, characters 8-43:
Error: This object has virtual methods.
       The following methods are virtual : foo
|}]
[%%expect.type {|
|}];;

class c = object(self) initializer self#foo end;;
[%%expect.error {|
File "_", line 1, characters 35-39:
Error: This expression has no method foo
|}]
[%%expect.type {|
|}];;

let o = object(self) initializer self#foo end;;
[%%expect.error {|
File "_", line 1, characters 33-37:
Error: This expression has no method foo
|}]
[%%expect.type {|
|}];;

let has_foo (x : < foo : int; ..>) = ()
class c = object(self) initializer has_foo self end;;
[%%expect.error {|
File "_", line 1, characters 10-51:
Error: This non-virtual class has undeclared virtual methods.
       The following methods were not declared : foo
|}]
[%%expect.type {|
|}];;

let o = object(self) initializer has_foo self end;;
[%%expect.error {|
File "_", line 1, characters 41-45:
Error: The value self has type <  > but an expression was expected of type
         < foo : int; .. >
       The first object type has no method foo
|}]
[%%expect.type {|
|}];;

class c = object(_ : < foo : int; ..>) end;;
[%%expect.error {|
File "_", line 1, characters 10-42:
Error: This non-virtual class has undeclared virtual methods.
       The following methods were not declared : foo
|}]
[%%expect.type {|
|}];;

class type ct = object(< foo : int; ..>) end;;
[%%expect.error {|
File "_", line 1, characters 16-44:
Error: This non-virtual class type has undeclared virtual methods.
       The following methods were not declared : foo
|}]
[%%expect.type {|
|}];;

let o = object(_ : < foo : int; ..>) end;;
[%%expect.error {|
File "_", line 1, characters 8-40:
Error: This object has undeclared virtual methods.
       The following methods were not declared : foo
|}]
[%%expect.type {|
|}];;

(* Shadowing/overriding methods in class types *)

class type c = object
  val x : int
  val x : float
end;;
[%%expect.type {|
class type c = object val x : float end
|}];;

class type c = object
  val x : int
  val mutable x : int
end;;
[%%expect.type {|
class type c = object val mutable x : int end
|}];;

class type c = object
  val mutable x : int
  val x : int
end;;
[%%expect.type {|
class type c = object val x : int end
|}];;

class type virtual c = object
  val virtual x : int
  val x : int
end;;
[%%expect.type {|
class type c = object val x : int end
|}];;

class type virtual c = object
  val x : int
  val virtual x : int
end;;
[%%expect.type {|
class type c = object val x : int end
|}];;

class type virtual c = object
  val x : int
  val virtual x : float
end;;
[%%expect.type {|
class type c = object val x : float end
|}];;

class c = object
  method virtual private test : unit
  method private test = ()
end

let () = (new c)#test
[%%expect.error {|
File "_", line 1, characters 9-16:
Error: This expression has type c
       It has no method test
|}]
[%%expect.type {|
|}];;

class c = object
  method virtual private test : unit
  method test = ()
end

let () = (new c)#test
[%%expect.type {|
|}];;

class virtual d = object
  method virtual private test : unit
end

class c = object
  inherit d
  method private test = ()
end

let () = (new c)#test
[%%expect.error {|
File "_", line 1, characters 9-16:
Error: This expression has type c
       It has no method test
|}]
[%%expect.type {|
|}];;

class c = object
  inherit d
  method test = ()
end

let () = (new c)#test
[%%expect.type {|
|}];;

class foo =
  object
    method private f (b : bool) = b
    inherit object
      method f (b : bool) = b
    end
  end
let _ = (new foo)#f true
[%%expect.type {|
- : bool
|}];;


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
[%%expect.type {|
|}];;

class virtual c : object
    method virtual m : int
end = object
    method m = 42
  end
[%%expect.type {|
class virtual c : object method virtual m : int end
|}];;

class virtual cv = object
    method virtual m : int
  end

class c : cv = object
    method m = 42
  end
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This non-virtual class type has virtual methods.
       The following methods are virtual : m
|}]
[%%expect.type {|
|}];;

class virtual c : cv = object
    method m = 41
  end
[%%expect.type {|
class virtual c : cv
|}];;

class c = cv
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This non-virtual class has virtual methods.
       The following methods are virtual : m
|}]
[%%expect.type {|
|}];;

class virtual c = cv
[%%expect.type {|
class virtual c : cv
|}];;

(** Test classes abbreviations with a recursive type *)
class ['a] c = object method m: (<x:'a; f:'b> as 'b) -> unit = fun _ -> () end
class d = ['a] c
[%%expect.error {|
File "_", line 1, characters 0-16:
Error: Some type variables are unbound in this type: class d : ['a] c
       The method m has type (< f : 'b; x : 'a > as 'b) -> unit where 'a
       is unbound
|}]
[%%expect.type {|
|}]
