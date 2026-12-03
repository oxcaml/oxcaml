(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-poly/poly.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

class ['b] ilist l = object
  val l = l
  method add x = {< l = x :: l >}
  method fold : 'a. f:('a -> 'b -> 'a) -> init:'a -> 'a =
    List.fold_left l
end
[%%expect.error {|
File "_", line 4, characters 19-20:
Error: The value l has type 'a list but an expression was expected of type
         'b -> 'c -> 'b
|}]
;;
;;

class point ~x ~y = object
  val x : int = x
  val y : int = y
  method x = x
  method y = y
end
;;
;;

class circle (p : #point) ~r = object
  val p = (p :> point)
  val r = r
  method virtual distance : 'a. (#point as 'a) -> float
  method distance p' =
    let dx = p#x - p'#x and dy = p#y - p'#y in
    let d = sqrt (float (dx * dx + dy * dy)) -. float r in
    if d < 0. then 0. else d
end
;;
;;

class type id_spec = object
  method id : 'a -> 'a
end
;;
;;

class number = object (self : 'self)
  val num = 0
  method num = num
  method succ = {< num = num + 1 >}
  method prev =
    self#switch ~zero:(fun () -> failwith "zero") ~prev:(fun x -> x)
  method switch : 'a. zero:(unit -> 'a) -> prev:('self -> 'a) -> 'a =
    fun ~zero ~prev ->
      if num = 0 then zero () else prev {< num = num - 1 >}
end
;;
;;

let id x = x
;;
class c = object
  method id : 'a. 'a -> 'a = id
end
;;
class c' = object
  inherit c
  method id = id
end
;;
class d = object
  inherit c as c
  val mutable count = 0
  method id x = count <- count+1; x
  method count = count
  method old : 'a. 'a -> 'a = c#id
end
;;
class ['a] olist l = object
  val l = l
  method fold : 'b. f:('a -> 'b -> 'b) -> init:'b -> 'b
      = List.fold_right l
  method cons a = {< l = a :: l >}
end
[%%expect.error {|
File "_", line 3, characters 8-25:
Error: This expression has type 'b list -> 'c -> 'c
       but an expression was expected of type
         f:('a -> 'd -> 'd) -> init:'d -> 'd
       A label f was expected
Hint: This function application is partial, maybe some arguments are missing.
|}]
;;
let sum (l : 'a #olist) = l#fold ~f:(fun x acc -> x+acc) ~init:0
[%%expect.error {|
File "_", line 1, characters 17-22:
Error: Unbound class type olist
|}]
;;
let count (l : 'a #olist) = l#fold ~f:(fun _ acc -> acc+1) ~init:0
[%%expect.error {|
File "_", line 1, characters 19-24:
Error: Unbound class type olist
|}]
;;
let append (l : 'a #olist) (l' : 'b #olist) =
  l#fold ~init:l' ~f:(fun x acc -> acc#cons x)
[%%expect.error {|
File "_", line 1, characters 20-25:
Error: Unbound class type olist
|}]
;;
;;

class type node_type =  object
  method as_variant : [> `Node of node_type]
end
class node : node_type = object (self)
  method as_variant : 'a. [> `Node of node_type] as 'a
                    = `Node (self :>  node_type)
end
class node = object (self : #node_type)
  method as_variant = `Node (self :> node_type)
end
;;

(* various old bugs *)
class virtual ['a] visitor =
object method virtual caseNil : 'a end
and virtual int_list =
object method virtual visit : 'a.('a visitor -> 'a) end
[%%expect.error {|
File "_", line 3, characters 30-51:
Error: The universal type variable 'a cannot be generalized:
       it escapes its scope.
|}]
;;

(* PR#8124 *)
type t = u and u = t
[%%expect.error {|
File "_", line 1, characters 0-10:
Error: The type abbreviation t is cyclic:
         t = u,
         u = t
|}]
;;

(* Wrong in 3.06 *)
type ('a,'b) t constraint 'a = 'b and ('a,'b) u = ('a,'b) t
[%%expect.error {|
File "_", line 1, characters 50-59:
Error: Constraints are not satisfied in this type.
       Type ('a, 'b) t should be an instance of ('c, 'c) t
|}]
;;

(* Full unification trace reported for "Constraints are not satisfied in this type" *)
type ('a,'b) t constraint 'a = 'b
               constraint 'a = int
  and 'a u = (float,string) t
[%%expect.error {|
File "_", line 2, characters 13-29:
Error: Constraints are not satisfied in this type.
       Type (float, string) t should be an instance of (int, int) t
       Type float is not compatible with type int
|}]

(* Example of wrong expansion *)
type 'a u = < m : 'a v > and 'a v = 'a list u
[%%expect.error {|
File "_", line 1, characters 0-24:
Error: This recursive type is not regular.
       The type constructor u is defined as
         type 'a u
       but it is used as
         'a list u
       after the following expansion(s):
         < m : 'a v > contains 'a v,
         'a v = 'a list u
       All uses need to match the definition for the recursive type to be regular.
|}]
;;

(* pass typetexp, but fails during Typedecl.check_recursion *)
type ('a1, 'b1) ty1 = 'a1 -> unit
  constraint 'a1 = [> `V1 of ('a1, 'b1) ty2 as 'b1]
and  ('a2, 'b2) ty2 = 'b2 -> unit
  constraint 'b2 = [> `V2 of ('a2, 'b2) ty1 as 'a2]
[%%expect.error {|
File "_", line 1, characters 0-51:
Error: The definition of ty1 contains a cycle:
         ([> `V1 of 'a ] as 'b, 'a) ty2 as 'a contains 'a
|}]
;;

(* PR#8359: expanding may change original in Ctype.unify2 *)
(* Note: since 3.11, the abbreviations are not used when printing
   a type where they occur recursively inside. *)
class type ['a, 'b] a = object
  method b: ('a, 'b) #b as 'b
  method as_a: ('a, 'b) a
end and ['a, 'b] b = object
  method a: ('a, 'b) #a as 'a
  method as_b: ('a, 'b) b
end
;;

class type ['b] ca = object ('s) inherit ['s, 'b] a end
class type ['a] cb = object ('s) inherit ['a, 's] b end
;;

(* final classes, etc... *)
class c = object method m = 1 end
let f () = object (self:c) method m = 1 end
let f () = object (self:c) method private n = 1 method m = self#n end
let f () = object method private n = 1 method m = {<>}#n end
[%%expect.warn {|
File "_", line 1, characters 11-60:
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: n.
|}]
let f () = object (self:c) method n = 1 method m = 2 end
[%%expect.error {|
File "_", line 1, characters 27-39:
Error: This object is expected to have type : c
       This type does not have a method n.
|}]
let f () = object (_:'s) constraint 's = < n : int > method m = 1 end
[%%expect.error {|
File "_", line 1, characters 53-65:
Error: This object is expected to have type : < n : int >
       This type does not have a method m.
|}]
class c = object (_ : 's)
  method x = 1
  method private m =
    object (self: 's) method x = 3 method private m = self end
end
[%%expect.error {|
File "_", line 3, characters 4-62:
Error: Cannot close type of object literal: < x : int; .. > as '_weak1
       it has been unified with the self type of a class that is not yet
       completely defined.
|}]
let o = object (_ : 's)
  method x = 1
  method private m =
    object (self: 's) method x = 3 method private m = self end
end
;;

(* Unsound! *)
fun (x : <m : 'a. 'a * <m: 'b. 'a * 'foo> > as 'foo) ->
  (x : <m : 'a. 'a * (<m:'b. 'a * <m:'c. 'c * 'bar> > as 'bar) >)
[%%expect.error {|
File "_", line 1, characters 3-4:
Error: The value x has type < m : 'a. 'a * < m : 'a * 'b > > as 'b
       but an expression was expected of type
         < m : 'a. 'a * (< m : 'a * < m : 'c. 'c * 'd > > as 'd) >
       The method m has type
       'a. 'a * (< m : 'a * < m : 'c. 'c * 'd > > as 'd),
       but the expected method type was
       'c. 'c * < m : 'a * < m : 'c. 'e > > as 'e
       The universal variable 'a would escape its scope
|}];;
type 'a foo = <m: 'b. 'a * 'a foo>
type foo' =   <m: 'a. 'a * 'a foo>
type 'a bar = <m: 'b. 'a * <m: 'c. 'c * 'a bar> >
type bar' =   <m: 'a. 'a * 'a bar >
let f (x : foo') = (x : bar')
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: The value x has type foo' = < m : 'a. 'a * 'a foo >
       but an expression was expected of type bar' = < m : 'a. 'a * 'a bar >
       Type 'a foo = < m : 'a * 'a foo > is not compatible with type
         'a bar = < m : 'a * < m : 'c. 'c * 'a bar > >
       Type 'a foo = < m : 'a * 'a foo > is not compatible with type
         < m : 'c. 'c * 'a bar >
       The method m has type 'a * < m : 'c. 'c * 'a bar >,
       but the expected method type was 'c. 'c * 'a bar
|}]
;;

(* Subtyping *)
type t = [`A|`B]
type v = private [> t];;
fun x -> (x : t :> v);;
type u = private [< t];;
fun x -> (x : u :> v);;
fun x -> (x : v :> u)
[%%expect.error {|
File "_", line 1, characters 9-21:
Error: Type v = [> `A | `B ] is not a subtype of u = [< `A | `B ]
|}];;
type v = private [< t];;
fun x -> (x : u :> v)
[%%expect.error {|
File "_", line 1, characters 9-21:
Error: Type u = [< `A | `B ] is not a subtype of v = [< `A | `B ]
|}];;
type p = <x:p>
type q = private <x:p; ..>;;
fun x -> (x : q :> p);;
fun x -> (x : p :> q)
[%%expect.error {|
File "_", line 1, characters 9-21:
Error: Type p = < x : p > is not a subtype of q = < x : p; .. >
       The second object type has an abstract row, it cannot be closed
|}];;
;;

(* polymorphic recursion *)
let rec f : 'a. 'a -> _ = fun x -> 1 and g x = f x
type 'a t = Leaf of 'a | Node of ('a * 'a) t
let rec depth : 'a. 'a t -> _ =
  function Leaf _ -> 1 | Node x -> 1 + depth x
let rec depth : 'a. 'a t -> _ =
  function Leaf _ -> 1 | Node x -> 1 + d x
and d x = depth x
let rec depth : 'a. 'a t -> _ =
  function Leaf x -> x | Node x -> 1 + depth x
[%%expect.error {|
File "_", line 1, characters 2-46:
Error: This definition has type int t -> int which is less general than
         'a. 'a t -> int
|}]
let rec depth : 'a. 'a t -> _ =
  function Leaf x -> x | Node x -> depth x
[%%expect.error {|
File "_", line 1, characters 2-42:
Error: This definition has type 'b t -> 'b which is less general than
         'a. 'a t -> 'c
|}]
let rec depth : 'a 'b. 'a t -> 'b =
  function Leaf x -> x | Node x -> depth x
[%%expect.error {|
File "_", line 1, characters 2-42:
Error: This definition has type 'c. 'c t -> 'c which is less general than
         'a 'b. 'a t -> 'b
|}]
let rec r : 'a. 'a list * 'b list ref = [], ref []
and q () = r
let f : 'a. _ -> _ = fun x -> x
let zero : 'a. [> `Int of int | `B of 'a] as 'a  = `Int 0
let zero : 'a. [< `Int of int] as 'a = `Int 0
[%%expect.error {|
File "_", line 1, characters 39-45:
Error: This constructor has type [> `Int of int ]
       but an expression was expected of type [< `Int of int ]
       The second variant type is bound to the universal type variable 'a,
       it may not allow the tag(s) `Int
|}]
;;

(* Polux Moon caml-list 2011-07-26 *)
module Polux = struct
  type 'par t = 'par
  let ident v = v
  class alias = object method alias : 'a . 'a t -> 'a = ident end
  let f (x : <m : 'a. 'a t>) = (x : <m : 'a. 'a>)
end
;;

(* PR#5224 *)
type 'x t = < f : 'y. 'y t >
[%%expect.error {|
File "_", line 1, characters 0-28:
Error: This recursive type is not regular.
       The type constructor t is defined as
         type 'x t
       but it is used as
         'y t.
       All uses need to match the definition for the recursive type to be regular.
|}]
;;

(* PR#6987 *)
type 'a t = V1 of 'a
[%%expect.error {|
File "_", line 1, characters 0-20:
Error: Illegal shadowing of included type t/2 by t/3.
File "_", line 1, characters 0-44:
  Type t/2 came from this include.
File "_", line 1, characters 8-13:
  The value depth has no valid type if t/2 is shadowed.
|}]

type ('c,'t) pvariant = [ `V of ('c * 't t) ]

class ['c] clss =
  object
    method mthod : 't . 'c -> 't t -> ('c, 't) pvariant = fun c x ->
      `V (c, x)
  end

let f2 = fun o c x -> match x with | V1 _ -> x

let rec f1 o c x =
  match (o :> _ clss)#mthod c x with
  | `V c -> f2 o c x

type t = <g>
and g = <a:t>
[%%expect.error {|
File "_", line 1, characters 10-11:
Error: The type constructor g is not yet completely defined
|}]

type t = <a:int>
type g = <t; t; t;>

type gg = <a:int->float; a:int>
[%%expect.error {|
File "_", line 1, characters 27-30:
Error: Method a has type int, which should be int -> float
|}]

module A = struct
  class type ['a] t1 = object method f : 'a end
end
type t = < int A.t1 >

type t = < int #A.t1 >
[%%expect.error {|
File "_", line 1, characters 11-20:
Error: Illegal open object type
|}]

(* #8701 *)
type 'a t = 'a constraint 'a = 'b list
type 'a s = 'a list
let id x = x

(* generalize spine of inherited methods too *)
class c = object (self) method m ?(x=0) () = x method n = self#m () end
class d = object (self) inherit c method n' = self#m () end

type u = < m : 'a. 'a s list * (< m : 'b. 'a s list * 'c > as 'c) >
type v = < m : 'a. 'a s list * 'c > as 'c

let f (x : u) = (x : v)
[%%expect.error {|
File "_", line 1, characters 17-18:
Error: The value x has type u but an expression was expected of type v
       The method m has type 'a s list * < m : 'b > as 'b,
       but the expected method type was 'a. 'a s list * < m : 'a. 'c > as 'c
       The universal variable 'a would escape its scope
|}]

type 'a w = Int: int w
let locally_abstract: type a. a w -> [> `X of a ] -> a = fun Int ->
  function
  | `X x -> x
  | _ -> 0

let nested: 'a.
  <m: 'b.
        <n:'irr.
             ('irr -> unit) * ([> `X of 'a | `Y of 'b ] -> 'a)
        >
  > -> 'a  =
  fun o -> (snd o#m#n) (`Y 0)

let fail: 'a . 'a -> [> `X of 'a ] -> 'a = fun x y ->
  match y with
  | `Y -> x
  | `X x -> x
[%%expect.error {|
File "_", line 2, characters 4-6:
Error: This pattern matches values of type [? `Y ]
       but a pattern was expected which matches values of type [> `X of 'a ]
       The second variant type is bound to the universal type variable 'b,
       it may not allow the tag(s) `Y
|}]

(** Nested object row variables *)
class type ['a] c = object
  method m: 'b. <n:'irr. ('irr -> unit) * (<x: 'a; y: 'b; .. > -> 'a) >
end
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: Some type variables are unbound in this type:
         class type ['a] c =
           object
             method m :
               < n : 'irr. ('irr -> unit) * (< x : 'a; y : 'b; .. > -> 'a) >
           end
       The method m has type
         'b.
           < n : 'irr.
                   ('irr -> unit) * ((< x : 'a; y : 'b; .. > as 'c) -> 'a) >
       where 'c is unbound
|}]
