(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(*
   Polymorphic methods are now available in the main branch.
   Enjoy.
*)

(* Tests for explicit polymorphism *)
open StdLabels;;

type 'a t = { t : 'a };;
type 'a fold = { fold : 'b. f:('b -> 'a -> 'b) -> init:'b -> 'b };;
let f l = { fold = List.fold_left l }
[%%expect.error {|
Line 1, characters 19-35:
1 | let f l = { fold = List.fold_left l }
                       ^^^^^^^^^^^^^^^^
Error: This expression has type "'a -> 'b list -> 'a"
       but an expression was expected of type
         "f:('c -> 'd -> 'c) -> init:'c -> 'c"
       A label "f" was expected
Hint: This function application is partial, maybe some arguments are missing.
|}];;
(f [1;2;3]).fold ~f:(+) ~init:0;;
[%%expect.error {|
Line 1, characters 1-2:
1 | (f [1;2;3]).fold ~f:(+) ~init:0;;
     ^
Error: Unbound value "f"
|}]
[%%expect.type {|
|}];;

type pty = {pv : 'a. 'a list};;
[%%expect.type {|
|}];;


type id = { id : 'a. 'a -> 'a };;
let id x = x;;
let {id} = id { id };;
[%%expect.type {|
|}];;

let px = {pv = []};;
[%%expect.type {|
|}];;

match px with
| {pv=[]} -> "OK"
| {pv=5::_} -> "int"
| {pv=true::_} -> "bool"
;;
[%%expect.warn {|
Lines 1-4, characters 0-24:
1 | match px with
2 | | {pv=[]} -> "OK"
3 | | {pv=5::_} -> "int"
4 | | {pv=true::_} -> "bool"
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "{pv=false::_}"
|}]
[%%expect.type {|
|}];;

match px with
| {pv=[]} -> "OK"
| {pv=true::_} -> "bool"
| {pv=5::_} -> "int"
;;
[%%expect.warn {|
Lines 1-4, characters 0-20:
1 | match px with
2 | | {pv=[]} -> "OK"
3 | | {pv=true::_} -> "bool"
4 | | {pv=5::_} -> "int"
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "{pv=0::_}"
|}]
[%%expect.type {|
|}];;

match px with
| {pv=[]} -> "OK"
| {pv=5::_} -> "int"
| {pv=true::_} -> "bool"
| {pv=false::_} -> "bool"
;;
[%%expect.type {|
|}];;

fun {pv=v} -> true::v, 1::v;;
[%%expect.type {|
|}];;

class ['b] ilist l = object
  val l = l
  method add x = {< l = x :: l >}
  method fold : 'a. f:('a -> 'b -> 'a) -> init:'a -> 'a =
    List.fold_left l
end
;;
[%%expect.error {|
Line 5, characters 19-20:
5 |     List.fold_left l
                       ^
Error: The value "l" has type "'a list" but an expression was expected of type
         "'b -> 'c -> 'b"
|}]
[%%expect.type {|
|}];;

class virtual ['a] vlist = object (_ : 'self)
  method virtual add : 'a -> 'self
  method virtual fold : 'b. f:('b -> 'a -> 'b) -> init:'b -> 'b
end
;;
[%%expect.type {|
|}];;

class ilist2 l = object
  inherit [int] vlist
  val l = l
  method add x = {< l = x :: l >}
  method fold = List.fold_left l
end
;;
[%%expect.error {|
Line 5, characters 31-32:
5 |   method fold = List.fold_left l
                                   ^
Error: The value "l" has type "int list" but an expression was expected of type
         "'a -> 'b -> 'a"
|}]
[%%expect.type {|
|}];;

let ilist2 l = object
  inherit [_] vlist
  val l = l
  method add x = {< l = x :: l >}
  method fold = List.fold_left l
end
;;
[%%expect.error {|
Line 5, characters 31-32:
5 |   method fold = List.fold_left l
                                   ^
Error: The value "l" has type "'a list" but an expression was expected of type
         "'b -> 'c -> 'b"
|}]
[%%expect.type {|
|}];;

class ['a] ilist3 l = object
  inherit ['a] vlist
  val l = l
  method add x = {< l = x :: l >}
  method fold = List.fold_left l
end
;;
[%%expect.error {|
Line 5, characters 31-32:
5 |   method fold = List.fold_left l
                                   ^
Error: The value "l" has type "'a list" but an expression was expected of type
         "'b -> 'c -> 'b"
|}]
[%%expect.type {|
|}];;

class ['a] ilist4 (l : 'a list) = object
  val l = l
  method virtual add : _
  method add x = {< l = x :: l >}
  method virtual fold : 'b. f:('b -> 'a -> 'b) -> init:'b -> 'b
  method fold = List.fold_left l
end
;;
[%%expect.error {|
Line 6, characters 31-32:
6 |   method fold = List.fold_left l
                                   ^
Error: The value "l" has type "'a list" but an expression was expected of type
         "'b -> 'c -> 'b"
|}]
[%%expect.type {|
|}];;

class ['a] ilist5 (l : 'a list) = object (self)
  val l = l
  method add x = {< l = x :: l >}
  method virtual fold : 'b. f:('b -> 'a -> 'b) -> init:'b -> 'b
  method virtual fold2 : 'b. f:('b -> 'a -> 'b) -> init:'b -> 'b
  method fold2 ~f ~init = self#fold ~f ~init:(self#fold ~f ~init)
  method fold = List.fold_left l
end
;;
[%%expect.error {|
Line 7, characters 31-32:
7 |   method fold = List.fold_left l
                                   ^
Error: The value "l" has type "'a list" but an expression was expected of type
         "'b -> 'c -> 'b"
|}]
[%%expect.type {|
|}];;

class ['a] ilist6 l = object (self)
  inherit ['a] vlist
  val l = l
  method add x = {< l = x :: l >}
  method virtual fold2 : 'b. f:('b -> 'a -> 'b) -> init:'b -> 'b
  method fold2 ~f ~init = self#fold ~f ~init:(self#fold ~f ~init)
  method fold = List.fold_left l
end
;;
[%%expect.error {|
Line 7, characters 31-32:
7 |   method fold = List.fold_left l
                                   ^
Error: The value "l" has type "'a list" but an expression was expected of type
         "'b -> 'c -> 'b"
|}]
[%%expect.type {|
|}];;

class virtual ['a] olist = object
  method virtual fold : 'c. f:('a -> 'c -> 'c) -> init:'c -> 'c
end
;;
[%%expect.type {|
|}];;

class ['a] onil = object
  inherit ['a] olist
  method fold ~f ~init = init
end
;;
[%%expect.type {|
|}];;

class ['a] ocons ~hd ~tl = object (_ : 'b)
  inherit ['a] olist
  val hd : 'a = hd
  val tl : 'a olist = tl
  method fold ~f ~init = f hd (tl#fold ~f ~init)
end
;;
[%%expect.type {|
|}];;

class ['a] ostream ~hd ~tl = object (_ : 'b)
  inherit ['a] olist
  val hd : 'a = hd
  val tl : _ #olist = (tl : 'a ostream)
  method fold ~f ~init = f hd (tl#fold ~f ~init)
  method empty = false
end
;;
[%%expect.type {|
|}];;

class ['a] ostream1 ~hd ~tl = object (self : 'b)
  inherit ['a] olist
  val hd = hd
  val tl : 'b = tl
  method hd = hd
  method tl = tl
  method fold ~f ~init =
    self#tl#fold ~f ~init:(f self#hd init)
end
[%%expect.type {|
|}];;

class vari = object
  method virtual m : 'a. ([< `A|`B|`C] as 'a) -> int
  method m = function `A -> 1 | `B|`C  -> 0
end
;;
[%%expect.type {|
|}];;

class vari = object
  method m : 'a. ([< `A|`B|`C] as 'a) -> int = function `A -> 1 | `B|`C -> 0
end
;;
[%%expect.type {|
|}];;

module V =
  struct
    type v = [`A | `B | `C]
    let m : [< v] -> int = function `A -> 1 | #v -> 0
  end
;;
[%%expect.type {|
|}];;

class varj = object
  method virtual m : 'a. ([< V.v] as 'a) -> int
  method m = V.m
end
;;
[%%expect.type {|
|}];;


module type T = sig
  class vari : object method m : 'a. ([< `A | `B | `C] as 'a) -> int end
end
;;
[%%expect.type {|
|}];;

module M0 = struct
  class vari = object
    method virtual m : 'a. ([< `A|`B|`C] as 'a) -> int
    method m = function `A -> 1 | `B|`C -> 0
  end
end
;;
[%%expect.type {|
|}];;

module M : T = M0
;;
[%%expect.type {|
|}];;

let v = new M.vari;;
[%%expect.type {|
|}];;

v#m `A;;
[%%expect.type {|
|}];;


class point ~x ~y = object
  val x : int = x
  val y : int = y
  method x = x
  method y = y
end
;;
[%%expect.type {|
|}];;

class color_point ~x ~y ~color = object
  inherit point ~x ~y
  val color : string = color
  method color = color
end
;;
[%%expect.type {|
|}];;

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
[%%expect.type {|
|}];;

let p0 = new point ~x:3 ~y:5
let p1 = new point ~x:10 ~y:13
let cp = new color_point ~x:12 ~y:(-5) ~color:"green"
let c = new circle p0 ~r:2
let d = floor (c#distance cp)
;;
let f (x : < m : 'a. 'a -> 'a >) = (x : < m : 'b. 'b -> 'b >)
;;
let f (x : < m : 'a. 'a -> 'a list >) = (x : < m : 'b. 'b -> 'c >)
;;
[%%expect.error {|
Line 1, characters 41-42:
1 | let f (x : < m : 'a. 'a -> 'a list >) = (x : < m : 'b. 'b -> 'c >)
                                             ^
Error: The value "x" has type "< m : 'b. 'b -> 'b list >"
       but an expression was expected of type "< m : 'b. 'b -> 'c >"
       The method "m" has type "'b. 'b -> 'b list",
       but the expected method type was "'b. 'b -> 'c"
       The universal variable "'b" would escape its scope
|}]
[%%expect.type {|
|}];;

class id = object
  method virtual id : 'a. 'a -> 'a
  method id x = x
end
;;
[%%expect.type {|
|}];;

class type id_spec = object
  method id : 'a -> 'a
end
;;
[%%expect.type {|
|}];;

class id_impl = object (_ : #id_spec)
  method id x = x
end
;;
[%%expect.type {|
|}];;

class a = object
  method m = (new b : id_spec)#id true
end
and b = object (_ : #id_spec)
  method id x = x
end
;;
[%%expect.type {|
|}];;


class ['a] id1 = object
  method virtual id : 'b. 'b -> 'a
  method id x = x
end
;;
[%%expect.error {|
Line 3, characters 12-17:
3 |   method id x = x
                ^^^^^
Error: This method has type "'a -> 'a" which is less general than "'b. 'b -> 'a"
|}]
[%%expect.type {|
|}];;

class id2 (x : 'a) = object
  method virtual id : 'b. 'b -> 'a
  method id x = x
end
;;
[%%expect.error {|
Line 3, characters 12-17:
3 |   method id x = x
                ^^^^^
Error: This method has type "'a -> 'a" which is less general than "'b. 'b -> 'a"
|}]
[%%expect.type {|
|}];;

class id3 x = object
  val x = x
  method virtual id : 'a. 'a -> 'a
  method id _ = x
end
;;
[%%expect.error {|
Line 4, characters 12-17:
4 |   method id _ = x
                ^^^^^
Error: This method has type "'b -> 'b" which is less general than "'a. 'a -> 'a"
|}]
[%%expect.type {|
|}];;

class id4 () = object
  val mutable r = None
  method virtual id : 'a. 'a -> 'a
  method id x =
    match r with
      None -> r <- Some x; x
    | Some y -> y
end
;;
[%%expect.error {|
Lines 4-7, characters 12-17:
4 | ............x =
5 |     match r with
6 |       None -> r <- Some x; x
7 |     | Some y -> y
Error: This method has type "'b -> 'b" which is less general than "'a. 'a -> 'a"
|}]
[%%expect.type {|
|}];;

class c = object
  method virtual m : 'a 'b. 'a -> 'b -> 'a
  method m x y = x
end
;;
[%%expect.type {|
|}];;


let f1 (f : id) = f#id 1, f#id true
;;
let f2 f = (f : id)#id 1, (f : id)#id true
;;
let f3 f = f#id 1, f#id true
[%%expect.error {|
Line 1, characters 24-28:
1 | let f3 f = f#id 1, f#id true
                            ^^^^
Error: The constructor "true" has type "bool"
       but an expression was expected of type "int"
|}]
;;
let f4 f = ignore(f : id); f#id 1, f#id true
;;
[%%expect.type {|
|}];;

class c = object
  method virtual m : 'a. (#id as 'a) -> int * bool
  method m (f : #id) = f#id 1, f#id true
end
;;
[%%expect.type {|
|}];;


class id2 = object (_ : 'b)
  method virtual id : 'a. 'a -> 'a
  method id x = x
  method mono (x : int) = x
end
;;
let app = new c #m (new id2)
;;
type 'a foo = 'a foo list
;;
[%%expect.error {|
Line 1, characters 0-25:
1 | type 'a foo = 'a foo list
    ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The type abbreviation "foo" is cyclic:
         "'a foo" = "'a foo list",
         "'a foo list" contains "'a foo"
|}]
[%%expect.type {|
|}];;

class ['a] bar (x : 'a) = object end
;;
type 'a foo = 'a foo bar
;;
[%%expect.type {|
|}];;

fun x -> (x : < m : 'a. 'a * 'b > as 'b)#m;;
fun x -> (x : < m : 'a. 'b * 'a list> as 'b)#m;;
let f x = (x : < m : 'a. 'b * (< n : 'a; .. > as 'a) > as 'b)#m;;
fun (x : < p : 'a. < m : 'a ; n : 'b ; .. > as 'a > as 'b) -> x#p;;
fun (x : <m:'a. 'a * <p:'b. 'b * 'c * 'd> as 'c> as 'd) -> x#m;;
(* printer is wrong on the next (no official syntax) *)
fun (x : <m:'a. <p:'a;..> >) -> x#m;;
[%%expect.type {|
|}];;

type sum = T of < id: 'a. 'a -> 'a > ;;
fun (T x) -> x#id;;
[%%expect.type {|
|}];;

type record = { r: < id: 'a. 'a -> 'a > } ;;
fun x -> x.r#id;;
fun {r=x} -> x#id;;
[%%expect.type {|
|}];;

class myself = object (self)
  method self : 'a. 'a -> 'b = fun _ -> self
end;;
[%%expect.type {|
|}];;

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
[%%expect.type {|
|}];;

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
Line 4, characters 8-25:
4 |       = List.fold_right l
            ^^^^^^^^^^^^^^^^^
Error: This expression has type "'b list -> 'c -> 'c"
       but an expression was expected of type
         "f:('a -> 'd -> 'd) -> init:'d -> 'd"
       A label "f" was expected
Hint: This function application is partial, maybe some arguments are missing.
|}]
;;
let sum (l : 'a #olist) = l#fold ~f:(fun x acc -> x+acc) ~init:0
;;
let count (l : 'a #olist) = l#fold ~f:(fun _ acc -> acc+1) ~init:0
;;
let append (l : 'a #olist) (l' : 'b #olist) =
  l#fold ~init:l' ~f:(fun x acc -> acc#cons x)
;;
[%%expect.type {|
|}];;

type 'a t = unit
;;
class o = object method x : 'a. ([> `A] as 'a) t -> unit = fun _ -> () end
;;
[%%expect.type {|
|}];;

class c = object method m = new d () end and d ?(x=0) () = object end;;
class d ?(x=0) () = object end and c = object method m = new d () end;;
[%%expect.type {|
|}];;

class type numeral = object method fold : ('a -> 'a) -> 'a -> 'a end
class zero = object (_ : #numeral) method fold f x = x end
class next (n : #numeral) =
  object (_ : #numeral) method fold f x = n#fold f (f x) end
;;
[%%expect.type {|
|}];;

class type node_type =  object
  method as_variant : [> `Node of node_type]
end;;
class node : node_type = object (self)
  method as_variant : 'a. [> `Node of node_type] as 'a
                    = `Node (self :>  node_type)
end;;
class node = object (self : #node_type)
  method as_variant = `Node (self :> node_type)
end;;
[%%expect.type {|
|}];;

type bad = {bad : 'a. 'a option ref};;
let bad = {bad = ref None}
[%%expect.error {|
Line 1, characters 17-25:
1 | let bad = {bad = ref None}
                     ^^^^^^^^
Error: This field value has type "'b option ref" which is less general than
         "'a. 'a option ref"
|}];;
type bad2 = {mutable bad2 : 'a. 'a option ref option};;
let bad2 = {bad2 = None};;
bad2.bad2 <- Some (ref None);;
[%%expect.error {|
Line 1, characters 13-28:
1 | bad2.bad2 <- Some (ref None);;
                 ^^^^^^^^^^^^^^^
Error: This field value has type "'b option ref option"
       which is less general than "'a. 'a option ref option"
|}]
[%%expect.type {|
|}];;

(* Type variable scope *)

let f (x: <m:'a. <p: 'a * 'b> as 'b>) (y : 'b) = ();;
let f (x: <m:'a. 'a * (<p:int*'b> as 'b)>) (y : 'b) = ();;
[%%expect.type {|
|}];;

(* PR#3643 *)

type 'a t= [`A of 'a];;
class c = object (self)
  method m :  'a. ([> 'a t] as 'a) -> unit
    = fun x -> self#m x
end;;
class c = object (self)
  method m : 'a. ([> 'a t] as 'a) -> unit = function
    | `A x' -> self#m x'
    | _ -> failwith "c#m"
end;;
class c = object (self)
  method m :  'a. ([> 'a t] as 'a) -> 'a = fun x -> self#m x
end;;
[%%expect.type {|
|}];;

(* use before instancing *)
class c = object method m : 'a. 'a option -> ([> `A] as 'a) = fun x -> `A end;;
[%%expect.type {|
|}];;

(* various old bugs *)
class virtual ['a] visitor =
object method virtual caseNil : 'a end
and virtual int_list =
object method virtual visit : 'a.('a visitor -> 'a) end;;
[%%expect.error {|
Line 4, characters 30-51:
4 | object method virtual visit : 'a.('a visitor -> 'a) end;;
                                  ^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable "'a" cannot be generalized:
       it escapes its scope.
|}]
[%%expect.type {|
|}];;

type ('a,'b) list_visitor = < caseNil : 'a; caseCons : 'b -> 'b list -> 'a >
type 'b alist = < visit : 'a. ('a,'b) list_visitor -> 'a >
[%%expect.type {|
|}];;

(* PR#8074 *)
class type ct = object ('s)
  method fold : ('b -> 's -> 'b) -> 'b -> 'b
end
type t = {f : 'a 'b. ('b -> (#ct as 'a) -> 'b) -> 'b};;
[%%expect.type {|
|}];;

(* PR#8124 *)
type t = u and u = t;;
[%%expect.error {|
Line 1, characters 0-10:
1 | type t = u and u = t;;
    ^^^^^^^^^^
Error: The type abbreviation "t" is cyclic:
         "t" = "u",
         "u" = "t"
|}]
[%%expect.type {|
|}];;

(* PR#8188 *)
class ['t] a = object constraint 't = [> `A of 't a] end
type t = [ `A of t a ];;
[%%expect.type {|
|}];;

(* Wrong in 3.06 *)
type ('a,'b) t constraint 'a = 'b and ('a,'b) u = ('a,'b) t;;
[%%expect.error {|
Line 1, characters 50-59:
1 | type ('a,'b) t constraint 'a = 'b and ('a,'b) u = ('a,'b) t;;
                                                      ^^^^^^^^^
Error: Constraints are not satisfied in this type.
       Type "('a, 'b) t" should be an instance of "('c, 'c) t"
|}]
[%%expect.type {|
|}];;

(* Full polymorphism if we do not expand *)
type 'a t = 'a and u = int t;;
[%%expect.type {|
|}];;

(* Loose polymorphism if we expand *)
type 'a t constraint 'a = int;;
type 'a u = 'a and 'a v = 'a u t
[%%expect.error {|
Line 1, characters 26-32:
1 | type 'a u = 'a and 'a v = 'a u t
                              ^^^^^^
Error: Constraints are not satisfied in this type.
       Type "'a u t" should be an instance of "int t"
|}];;
type 'a u = 'a and 'a v = 'a u t constraint 'a = int;;
[%%expect.type {|
|}];;

(* Behaviour is unstable *)
type g = int;;
type 'a t = unit constraint 'a = g;;
type 'a u = 'a and 'a v = 'a u t
[%%expect.error {|
Line 1, characters 26-32:
1 | type 'a u = 'a and 'a v = 'a u t
                              ^^^^^^
Error: Constraints are not satisfied in this type.
       Type "'a u t" should be an instance of "g t"
|}];;
type 'a u = 'a and 'a v = 'a u t constraint 'a = int;;
[%%expect.type {|
|}];;

(* Full unification trace reported for "Constraints are not satisfied in this type" *)
type ('a,'b) t constraint 'a = 'b
               constraint 'a = int
  and 'a u = (float,string) t;;
[%%expect.error {|
Line 3, characters 13-29:
3 |   and 'a u = (float,string) t;;
                 ^^^^^^^^^^^^^^^^
Error: Constraints are not satisfied in this type.
       Type "(float, string) t" should be an instance of "(int, int) t"
       Type "float" is not compatible with type "int"
|}]
[%%expect.type {|
|}]

(* Example of wrong expansion *)
type 'a u = < m : 'a v > and 'a v = 'a list u;;
[%%expect.error {|
Line 1, characters 0-24:
1 | type 'a u = < m : 'a v > and 'a v = 'a list u;;
    ^^^^^^^^^^^^^^^^^^^^^^^^
Error: This recursive type is not regular.
       The type constructor "u" is defined as
         type "'a u"
       but it is used as
         "'a list u"
       after the following expansion(s):
         "< m : 'a v >" contains "'a v",
         "'a v" = "'a list u"
       All uses need to match the definition for the recursive type to be regular.
|}]
[%%expect.type {|
|}];;

(* PR#8198: Ctype.matches *)
type 'a t = 'a
type 'a u = A of 'a t;;
[%%expect.type {|
|}];;

(* Unification of cyclic terms *)
type 'a t = < a : 'a >;;
fun (x : 'a t as 'a) -> (x : 'b t);;
type u = 'a t as 'a;;
[%%expect.type {|
|}];;


(* pass typetexp, but fails during Typedecl.check_recursion *)
type ('a1, 'b1) ty1 = 'a1 -> unit
  constraint 'a1 = [> `V1 of ('a1, 'b1) ty2 as 'b1]
and  ('a2, 'b2) ty2 = 'b2 -> unit
  constraint 'b2 = [> `V2 of ('a2, 'b2) ty1 as 'a2];;
[%%expect.error {|
Lines 1-2, characters 0-51:
1 | type ('a1, 'b1) ty1 = 'a1 -> unit
2 |   constraint 'a1 = [> `V1 of ('a1, 'b1) ty2 as 'b1]
Error: The definition of "ty1" contains a cycle:
         "([> `V1 of 'a ] as 'b, 'a) ty2 as 'a" contains "'a"
|}]
[%%expect.type {|
|}];;

(* PR#8359: expanding may change original in Ctype.unify2 *)
(* Note: since 3.11, the abbreviations are not used when printing
   a type where they occur recursively inside. *)
class type ['a, 'b] a = object
  method b: ('a, 'b) #b as 'b
  method as_a: ('a, 'b) a
end and ['a, 'b] b = object
  method a: ('a, 'b) #a as 'a
  method as_b: ('a, 'b) b
end;;
[%%expect.type {|
|}];;

class type ['b] ca = object ('s) inherit ['s, 'b] a end;;
class type ['a] cb = object ('s) inherit ['a, 's] b end;;
[%%expect.type {|
|}];;

type bt = 'b ca cb as 'b
;;
[%%expect.type {|
|}];;

(* final classes, etc... *)
class c = object method m = 1 end;;
let f () = object (self:c) method m = 1 end;;
let f () = object (self:c) method private n = 1 method m = self#n end;;
let f () = object method private n = 1 method m = {<>}#n end
[%%expect.warn {|
Line 1, characters 11-60:
1 | let f () = object method private n = 1 method m = {<>}#n end
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: "n".
|}];;
let f () = object (self:c) method n = 1 method m = 2 end
[%%expect.error {|
Line 1, characters 27-39:
1 | let f () = object (self:c) method n = 1 method m = 2 end
                               ^^^^^^^^^^^^
Error: This object is expected to have type : "c"
       This type does not have a method "n".
|}];;
let f () = object (_:'s) constraint 's = < n : int > method m = 1 end
[%%expect.error {|
Line 1, characters 53-65:
1 | let f () = object (_:'s) constraint 's = < n : int > method m = 1 end
                                                         ^^^^^^^^^^^^
Error: This object is expected to have type : "< n : int >"
       This type does not have a method "m".
|}];;
class c = object (_ : 's)
  method x = 1
  method private m =
    object (self: 's) method x = 3 method private m = self end
end
[%%expect.error {|
Line 4, characters 4-62:
4 |     object (self: 's) method x = 3 method private m = self end
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Cannot close type of object literal: "< x : int; .. > as '_weak1"
       it has been unified with the self type of a class that is not yet
       completely defined.
|}];;
let o = object (_ : 's)
  method x = 1
  method private m =
    object (self: 's) method x = 3 method private m = self end
end;;
[%%expect.type {|
|}];;


(* Unsound! *)
fun (x : <m : 'a. 'a * <m: 'b. 'a * 'foo> > as 'foo) ->
  (x : <m : 'a. 'a * (<m:'b. 'a * <m:'c. 'c * 'bar> > as 'bar) >)
[%%expect.error {|
Line 2, characters 3-4:
2 |   (x : <m : 'a. 'a * (<m:'b. 'a * <m:'c. 'c * 'bar> > as 'bar) >)
       ^
Error: The value "x" has type "< m : 'a. 'a * < m : 'a * 'b > > as 'b"
       but an expression was expected of type
         "< m : 'a. 'a * (< m : 'a * < m : 'c. 'c * 'd > > as 'd) >"
       The method "m" has type
       "'a. 'a * (< m : 'a * < m : 'c. 'c * 'd > > as 'd)",
       but the expected method type was
       "'c. 'c * < m : 'a * < m : 'c. 'e > > as 'e"
       The universal variable "'a" would escape its scope
|}];;
type 'a foo = <m: 'b. 'a * 'a foo>
type foo' =   <m: 'a. 'a * 'a foo>
type 'a bar = <m: 'b. 'a * <m: 'c. 'c * 'a bar> >
type bar' =   <m: 'a. 'a * 'a bar >
let f (x : foo') = (x : bar');;
[%%expect.error {|
Line 1, characters 20-21:
1 | let f (x : foo') = (x : bar');;
                        ^
Error: The value "x" has type "foo'" = "< m : 'a. 'a * 'a foo >"
       but an expression was expected of type "bar'" = "< m : 'a. 'a * 'a bar >"
       Type "'a foo" = "< m : 'a * 'a foo >" is not compatible with type
         "'a bar" = "< m : 'a * < m : 'c. 'c * 'a bar > >"
       Type "'a foo" = "< m : 'a * 'a foo >" is not compatible with type
         "< m : 'c. 'c * 'a bar >"
       The method "m" has type "'a * < m : 'c. 'c * 'a bar >",
       but the expected method type was "'c. 'c * 'a bar"
|}]
[%%expect.type {|
|}];;

fun (x : <m : 'a. 'a * ('a * <m : 'a. 'a * 'foo> as 'foo)>) ->
  (x : <m : 'b. 'b * ('b * <m : 'c. 'c * ('c * 'bar)>)> as 'bar)
[%%expect.error {|
Line 2, characters 3-4:
2 |   (x : <m : 'b. 'b * ('b * <m : 'c. 'c * ('c * 'bar)>)> as 'bar)
       ^
Error: The value "x" has type "< m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) >"
       but an expression was expected of type
         "< m : 'b. 'b * ('b * < m : 'c. 'c * ('c * 'd) >) > as 'd"
       The method "m" has type "'c. 'c * ('b * < m : 'c. 'e >) as 'e",
       but the expected method type was
       "'c. 'c * ('c * < m : 'b. 'b * ('b * < m : 'c. 'f >) >) as 'f"
|}];;
fun (x : <m : 'a. 'a * ('a * <m : 'a. 'a * 'foo> as 'foo)>) ->
  (x : <m : 'b. 'b * ('b * <m : 'c. 'c * ('b * 'bar)>)> as 'bar)
[%%expect.error {|
Line 2, characters 3-4:
2 |   (x : <m : 'b. 'b * ('b * <m : 'c. 'c * ('b * 'bar)>)> as 'bar)
       ^
Error: The value "x" has type "< m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) >"
       but an expression was expected of type
         "< m : 'b. 'b * ('b * < m : 'c. 'c * ('b * 'd) >) > as 'd"
       The method "m" has type
       "'c. 'c * ('b * < m : 'b. 'b * ('b * < m : 'c. 'e >) >) as 'e",
       but the expected method type was
       "'b. 'b * ('b * < m : 'c. 'c * ('b * < m : 'b. 'f >) >) as 'f"
       The universal variable "'b" would escape its scope
|}];;
fun (x : <m : 'a. 'a * ('a * 'foo)> as 'foo) ->
  (x : <m : 'b. 'b * ('b * <m:'c. 'c * 'bar> as 'bar)>)
[%%expect.error {|
Line 2, characters 3-4:
2 |   (x : <m : 'b. 'b * ('b * <m:'c. 'c * 'bar> as 'bar)>)
       ^
Error: The value "x" has type "< m : 'b. 'b * ('b * 'a) > as 'a"
       but an expression was expected of type
         "< m : 'b. 'b * ('b * < m : 'c. 'c * 'd > as 'd) >"
       The method "m" has type "'b. 'b * ('b * < m : 'c. 'c * 'd > as 'd)",
       but the expected method type was "'c. 'c * ('b * < m : 'c. 'e >) as 'e"
       The universal variable "'b" would escape its scope
|}];;
let f x =
    (x : <m : 'a. 'a -> ('a * <m:'c. 'c -> 'bar> as 'bar)>
       :> <m : 'a. 'a -> ('a * 'foo)> as 'foo);;
[%%expect.error {|
Lines 2-3, characters 4-46:
2 | ....(x : <m : 'a. 'a -> ('a * <m:'c. 'c -> 'bar> as 'bar)>
3 |        :> <m : 'a. 'a -> ('a * 'foo)> as 'foo)..
Error: Type "< m : 'a. 'a -> ('a * < m : 'c. 'c -> 'b > as 'b) >"
       is not a subtype of "< m : 'a. 'a -> 'a * 'd > as 'd"
       Type "'c. 'c -> 'a * < m : 'c. 'e > as 'e" is not a subtype of
         "'a. 'a -> 'a * < m : 'a. 'f > as 'f"
       The universal variable "'a" would escape its scope
|}]
[%%expect.type {|
|}];;

module M
: sig val f : (<m : 'b. 'b * ('b * <m:'c. 'c * 'bar> as 'bar)>) -> unit end
= struct let f (x : <m : 'a. 'a * ('a * 'foo)> as 'foo) = () end
[%%expect.error {|
Line 3, characters 2-64:
3 | = struct let f (x : <m : 'a. 'a * ('a * 'foo)> as 'foo) = () end
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig val f : (< m : 'a. 'a * ('a * 'b) > as 'b) -> unit end
       is not included in
         sig
           val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > -> unit
         end
       Values do not match:
         val f : (< m : 'a. 'a * ('a * 'b) > as 'b) -> unit
       is not included in
         val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > -> unit
       The type "(< m : 'a. 'a * ('a * 'd) > as 'd) -> unit"
       is not compatible with the type
         "< m : 'b. 'b * ('b * < m : 'c. 'c * 'e > as 'e) > -> unit"
       The method "m" has type "'a. 'a * ('a * < m : 'a. 'f >) as 'f",
       but the expected method type was "'c. 'c * ('b * < m : 'c. 'g >) as 'g"
       The universal variable "'b" would escape its scope
|}];;
module M
: sig type t = <m : 'b. 'b * ('b * <m:'c. 'c * 'bar> as 'bar)> end
= struct type t = <m : 'a. 'a * ('a * 'foo)> as 'foo end;;
[%%expect.error {|
Line 3, characters 2-56:
3 | = struct type t = <m : 'a. 'a * ('a * 'foo)> as 'foo end;;
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig type t = < m : 'a. 'a * ('a * 'b) > as 'b end
       is not included in
         sig type t = < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > end
       Type declarations do not match:
         type t = < m : 'a. 'a * ('a * 'b) > as 'b
       is not included in
         type t = < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) >
       The type "< m : 'a. 'a * ('a * 'd) > as 'd" is not equal to the type
         "< m : 'b. 'b * ('b * < m : 'c. 'c * 'e > as 'e) >"
       The method "m" has type "'a. 'a * ('a * < m : 'a. 'f >) as 'f",
       but the expected method type was "'c. 'c * ('b * < m : 'c. 'g >) as 'g"
       The universal variable "'b" would escape its scope
|}]
[%%expect.type {|
|}];;

module M : sig type 'a t type u = <m: 'a. 'a t> end
= struct type 'a t = int type u = <m: int> end;;
module M : sig type 'a t val f : <m: 'a. 'a t> -> int end
= struct type 'a t = int let f (x : <m:int>) = x#m end;;
(* The following should be accepted too! *)
module M : sig type 'a t val f : <m: 'a. 'a t> -> int end
= struct type 'a t = int let f x = x#m end;;
[%%expect.type {|
|}];;

let f x y =
  ignore (x :> <m:'a.'a -> 'c * < > > as 'c);
  ignore (y :> <m:'b.'b -> 'd * < > > as 'd);
  x = y;;
[%%expect.type {|
|}];;


(* Subtyping *)

type t = [`A|`B];;
type v = private [> t];;
fun x -> (x : t :> v);;
type u = private [< t];;
fun x -> (x : u :> v);;
fun x -> (x : v :> u)
[%%expect.error {|
Line 1, characters 9-21:
1 | fun x -> (x : v :> u)
             ^^^^^^^^^^^^
Error: Type "v" = "[> `A | `B ]" is not a subtype of "u" = "[< `A | `B ]"
|}];;
type v = private [< t];;
fun x -> (x : u :> v)
[%%expect.error {|
Line 1, characters 9-21:
1 | fun x -> (x : u :> v)
             ^^^^^^^^^^^^
Error: Type "u" = "[< `A | `B ]" is not a subtype of "v" = "[< `A | `B ]"
|}];;
type p = <x:p>;;
type q = private <x:p; ..>;;
fun x -> (x : q :> p);;
fun x -> (x : p :> q);;
[%%expect.error {|
Line 1, characters 9-21:
1 | fun x -> (x : p :> q);;
             ^^^^^^^^^^^^
Error: Type "p" = "< x : p >" is not a subtype of "q" = "< x : p; .. >"
       The second object type has an abstract row, it cannot be closed
|}]
[%%expect.type {|
|}];;

let f1 x =
  (x : <m:'a. (<p:int;..> as 'a) -> int>
    :> <m:'b. (<p:int;q:int;..> as 'b) -> int>)
[%%expect.error {|
Lines 2-3, characters 2-47:
2 | ..(x : <m:'a. (<p:int;..> as 'a) -> int>
3 |     :> <m:'b. (<p:int;q:int;..> as 'b) -> int>)
Error: Type "< m : 'a. (< p : int; .. > as 'a) -> int >" is not a subtype of
         "< m : 'b. (< p : int; q : int; .. > as 'b) -> int >"
       Type "< p : int; q : int; .. >" is not a subtype of "< p : int; .. >"
|}];;
let f2 x =
  (x : <m:'a. (<p:<a:int>;..> as 'a) -> int>
    :> <m:'b. (<p:<a:int;b:int>;..> as 'b) -> int>);;
let f3 x =
  (x : <m:'a. (<p:<a:int;b:int>;..> as 'a) -> int>
    :> <m:'b. (<p:<a:int>;..> as 'b) -> int>)
[%%expect.error {|
Lines 2-3, characters 2-45:
2 | ..(x : <m:'a. (<p:<a:int;b:int>;..> as 'a) -> int>
3 |     :> <m:'b. (<p:<a:int>;..> as 'b) -> int>)
Error: Type "< m : 'a. (< p : < a : int; b : int >; .. > as 'a) -> int >"
       is not a subtype of "< m : 'b. (< p : < a : int >; .. > as 'b) -> int >"
       Type "< a : int >" is not a subtype of "< a : int; b : int >"
       The first object type has no method "b"
|}];;
let f4 x = (x : <p:<a:int;b:int>;..> :> <p:<a:int>;..>)
[%%expect.error {|
Line 1, characters 11-55:
1 | let f4 x = (x : <p:<a:int;b:int>;..> :> <p:<a:int>;..>)
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "< p : < a : int; b : int >; .. >" is not a subtype of
         "< p : < a : int >; .. >"
       The second object type has no method "b"
|}];;
let f5 x =
  (x : <m:'a. [< `A of <p:int> ] as 'a> :> <m:'a. [< `A of < > ] as 'a>);;
let f6 x =
  (x : <m:'a. [< `A of < > ] as 'a> :> <m:'a. [< `A of <p:int> ] as 'a>);;
[%%expect.error {|
Line 2, characters 2-72:
2 |   (x : <m:'a. [< `A of < > ] as 'a> :> <m:'a. [< `A of <p:int> ] as 'a>);;
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "< m : 'a. [< `A of <  > ] as 'a >" is not a subtype of
         "< m : 'b. [< `A of < p : int > ] as 'b >"
       Type "<  >" is not a subtype of "< p : int >"
       The first object type has no method "p"
|}]
[%%expect.type {|
|}];;

(* Keep sharing the epsilons *)
let f x = if true then (x : < m : 'a. 'a -> 'a >) else x;;
fun x -> (f x)#m;; (* Warning 18 *)
let f (x, y) = if true then (x : < m : 'a. 'a -> 'a >) else x;;
fun x -> (f (x,x))#m;; (* Warning 18 *)
let f x = if true then [| (x : < m : 'a. 'a -> 'a >) |] else [|x|];;
fun x -> (f x).(0)#m;; (* Warning 18 *)
[%%expect.type {|
|}];;

(* Not really principal? *)
class c = object method id : 'a. 'a -> 'a = fun x -> x end;;
type u = c option;;
let just = function None -> failwith "just" | Some x -> x;;
let f x = let l = [Some x; (None : u)] in (just(List.hd l))#id;;
let g x =
  let none = (fun y -> ignore [y;(None:u)]; y) None in
  let x = List.hd [Some x; none] in (just x)#id;;
let h x =
  let none = let y = None in ignore [y;(None:u)]; y in
  let x = List.hd [Some x; none] in (just x)#id;;
[%%expect.type {|
|}];;

(* Only solved for parameterless abbreviations *)
type 'a u = c option;;
let just = function None -> failwith "just" | Some x -> x;;
let f x = let l = [Some x; (None : _ u)] in (just(List.hd l))#id;;
[%%expect.type {|
|}];;

(* polymorphic recursion *)

let rec f : 'a. 'a -> _ = fun x -> 1 and g x = f x;;
type 'a t = Leaf of 'a | Node of ('a * 'a) t;;
let rec depth : 'a. 'a t -> _ =
  function Leaf _ -> 1 | Node x -> 1 + depth x;;
let rec depth : 'a. 'a t -> _ =
  function Leaf _ -> 1 | Node x -> 1 + d x
and d x = depth x;; (* fails *)
let rec depth : 'a. 'a t -> _ =
  function Leaf x -> x | Node x -> 1 + depth x
[%%expect.error {|
Line 2, characters 2-46:
2 |   function Leaf x -> x | Node x -> 1 + depth x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "int t -> int" which is less general than
         "'a. 'a t -> int"
|}];; (* fails *)
let rec depth : 'a. 'a t -> _ =
  function Leaf x -> x | Node x -> depth x
[%%expect.error {|
Line 2, characters 2-42:
2 |   function Leaf x -> x | Node x -> depth x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'b t -> 'b" which is less general than
         "'a. 'a t -> 'c"
|}];; (* fails *)
let rec depth : 'a 'b. 'a t -> 'b =
  function Leaf x -> x | Node x -> depth x
[%%expect.error {|
Line 2, characters 2-42:
2 |   function Leaf x -> x | Node x -> depth x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'c. 'c t -> 'c" which is less general than
         "'a 'b. 'a t -> 'b"
|}];; (* fails *)
let rec r : 'a. 'a list * 'b list ref = [], ref []
and q () = r;;
let f : 'a. _ -> _ = fun x -> x;;
let zero : 'a. [> `Int of int | `B of 'a] as 'a  = `Int 0;; (* ok *)
let zero : 'a. [< `Int of int] as 'a = `Int 0;; (* fails *)
[%%expect.error {|
Line 1, characters 39-45:
1 | let zero : 'a. [< `Int of int] as 'a = `Int 0;; (* fails *)
                                           ^^^^^^
Error: This constructor has type "[> `Int of int ]"
       but an expression was expected of type "[< `Int of int ]"
       The second variant type is bound to the universal type variable "'a",
       it may not allow the tag(s) "`Int"
|}]
[%%expect.type {|
|}];;

(* compare with records (should be the same) *)
type t = {f: 'a. [> `Int of int | `B of 'a] as 'a}
[%%expect.error {|
Line 1, characters 0-50:
1 | type t = {f: 'a. [> `Int of int | `B of 'a] as 'a}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/3".
Line 1, characters 0-44:
1 | type 'a t = Leaf of 'a | Node of ('a * 'a) t;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 8-13:
1 | let rec depth : 'a. 'a t -> _ =
            ^^^^^
  The value "depth" has no valid type if "t/2" is shadowed.
|}]
let zero = {f = `Int 0} ;;
type t = {f: 'a. [< `Int of int] as 'a}
let zero = {f = `Int 0} ;; (* fails *)
[%%expect.error {|
Line 1, characters 16-22:
1 | let zero = {f = `Int 0} ;; (* fails *)
                    ^^^^^^
Error: This constructor has type "[> `Int of int ]"
       but an expression was expected of type "[< `Int of int ]"
       The second variant type is bound to the universal type variable "'a",
       it may not allow the tag(s) "`Int"
|}]
[%%expect.type {|
|}];;

(* Yet another example *)
let rec id : 'a. 'a -> 'a = fun x -> x
and neg i b = (id (-i), id (not b));;
[%%expect.type {|
|}];;

(* De Xavier *)

type t = A of int | B of (int*t) list | C of (string*t) list
[%%expect.type {|
|}];;

let rec transf f = function
  | A x -> f x
  | B l -> B (transf_alist f l)
  | C l -> C (transf_alist f l)
and transf_alist : 'a. _ -> ('a*t) list -> ('a*t) list = fun f -> function
  | [] -> []
  | (k,v)::tl -> (k, transf f v) :: transf_alist f tl
;;
[%%expect.type {|
|}];;

(* PR#4862 *)

type t = {f: 'a. ('a list -> int) Lazy.t}
let l : t = { f = lazy (raise Not_found)};;
[%%expect.type {|
|}];;

(* variant *)
type t = {f: 'a. 'a -> unit};;
let f ?x y = () in {f};;
let f ?x y = y in {f};; (* fail *)
[%%expect.error {|
Line 1, characters 19-20:
1 | let f ?x y = y in {f};; (* fail *)
                       ^
Error: This field value has type "unit -> unit" which is less general than
         "'a. 'a -> unit"
|}]
[%%expect.type {|
|}];;

(* Polux Moon caml-list 2011-07-26 *)
module Polux = struct
  type 'par t = 'par
  let ident v = v
  class alias = object method alias : 'a . 'a t -> 'a = ident end
  let f (x : <m : 'a. 'a t>) = (x : <m : 'a. 'a>)
end;;
[%%expect.type {|
|}];;

(* PR#5560 *)

let (a, b) = (raise Exit : int * int);;
type t = { foo : int }
let {foo} = (raise Exit : t);;
type s = A of int
let (A x) = (raise Exit : s);;
[%%expect.type {|
|}];;

(* PR#5224 *)

type 'x t = < f : 'y. 'y t >;;
[%%expect.error {|
Line 1, characters 0-28:
1 | type 'x t = < f : 'y. 'y t >;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This recursive type is not regular.
       The type constructor "t" is defined as
         type "'x t"
       but it is used as
         "'y t".
       All uses need to match the definition for the recursive type to be regular.
|}]
[%%expect.type {|
|}];;

(* PR#6056, PR#6057 *)
let using_match b =
  let f =
    match b with
    | true -> fun x -> x
    | false -> fun x -> x
  in
  f 0,f
;;
[%%expect.type {|
|}];;

match (fun x -> x), fun x -> x with x, y -> x, y;;
match fun x -> x with x -> x, x;;
[%%expect.type {|
|}];;

(* PR#6744 *)
(* ok *)
let n = object
  method m : 'x 'o. ([< `Foo of 'x] as 'o) -> 'x = fun x -> assert false
end;;
[%%expect.type {|
|}];;
(* ok, due to implicit `'o. [< `Foo of _ ] as 'o`  *)
let n =
  object method m : 'x. [< `Foo of 'x] -> 'x = fun x -> assert false end;;
[%%expect.type {|
|}];;
(* fail *)
let (n : < m : 'a. [< `Foo of int] -> 'a >) =
  object method m : 'x. [< `Foo of 'x] -> 'x = fun x -> assert false end;;
[%%expect.error {|
Line 2, characters 2-72:
2 |   object method m : 'x. [< `Foo of 'x] -> 'x = fun x -> assert false end;;
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "< m : 'b 'x. ([< `Foo of 'x ] as 'b) -> 'x >"
       but an expression was expected of type
         "< m : 'a. [< `Foo of int ] -> 'a >"
       Types for tag "`Foo" are incompatible
|}]
[%%expect.type {|
|}];;
(* fail *)
let (n : 'b -> < m : 'a . ([< `Foo of int] as 'b) -> 'a >) = fun x ->
  object method m : 'x. [< `Foo of 'x] -> 'x = fun x -> assert false end;;
[%%expect.error {|
Line 2, characters 2-72:
2 |   object method m : 'x. [< `Foo of 'x] -> 'x = fun x -> assert false end;;
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "< m : 'b 'x. ([< `Foo of 'x ] as 'b) -> 'x >"
       but an expression was expected of type
         "< m : 'a. [< `Foo of int ] -> 'a >"
       Types for tag "`Foo" are incompatible
|}]
[%%expect.type {|
|}];;
(* ok *)
let f (n : < m : 'a 'r. [< `Foo of 'a & int | `Bar] as 'r >) =
  (n : < m : 'b 'r. [< `Foo of 'b & int | `Bar] as 'r >)
[%%expect.type {|
|}]
(* fail? *)
let f (n : < m : 'a 'r. [< `Foo of 'a & int | `Bar] as 'r >) =
  (n : < m : 'b 'r. [< `Foo of int & 'b | `Bar] as 'r >)
[%%expect.error {|
Line 2, characters 3-4:
2 |   (n : < m : 'b 'r. [< `Foo of int & 'b | `Bar] as 'r >)
       ^
Error: The value "n" has type "< m : 'a 'c. [< `Bar | `Foo of 'a & int ] as 'c >"
       but an expression was expected of type
         "< m : 'b 'd. [< `Bar | `Foo of int & 'b ] as 'd >"
       Types for tag "`Foo" are incompatible
|}]
[%%expect.type {|
|}]
(* ok (with implicit universal quantification) *)
(* ok (with implicit universal quantification) *)
let f (n : < m : 'a. [< `Foo of 'a & int | `Bar] >) =
  (n : < m : 'b. [< `Foo of 'b & int | `Bar] >)
[%%expect.type {|
|}]

(* PR#6171 *)
let f b (x: 'x) =
  let module M = struct type t = A end in
  if b then x else M.A;;
[%%expect.error {|
Line 3, characters 19-22:
3 |   if b then x else M.A;;
                       ^^^
Error: The constructor "M.A" has type "M.t"
       but an expression was expected of type "'x"
       The type constructor "M.t" would escape its scope
|}]
[%%expect.type {|
|}];;


(* PR#6987 *)
type 'a t = V1 of 'a

type ('c,'t) pvariant = [ `V of ('c * 't t) ]

class ['c] clss =
  object
    method mthod : 't . 'c -> 't t -> ('c, 't) pvariant = fun c x ->
      `V (c, x)
  end;;

let f2 = fun o c x -> match x with | V1 _ -> x

let rec f1 o c x =
  match (o :> _ clss)#mthod c x with
  | `V c -> f2 o c x;;
[%%expect.type {|
|}]

(* PR#7285 *)
type (+'a,-'b) foo = private int;;
let f (x : int) : ('a,'a) foo = Obj.magic x;;
let x = f 3;;
[%%expect.type {|
|}]


(* PR#7344*)
let rec f : unit -> < m: 'a. 'a -> 'a> = fun () ->
  let x = f () in
  ignore (x#m 1);
  ignore (x#m "hello");
  assert false;;
[%%expect.type {|
|}]

(* PR#7395 *)
type u
type 'a t = u;;
let c (f : u -> u) =
 object
   method apply: 'a. 'a t -> 'a t = fun x -> f x
 end;;
[%%expect.type {|
|}]

(* PR#7496 *)
let f (x : < m: 'a. ([< `Foo of int & float] as 'a) -> unit>)
         : < m: 'a. ([< `Foo of int & float] as 'a) -> unit> = x;;

type t = { x : 'a. ([< `Foo of int & float ] as 'a) -> unit };;
let f t = { x = t.x };;
[%%expect.type {|
|}]

type t = <m:int>
type g = <n:string; t>
type h = <x:string; y:int; g>
[%%expect.type {|
|}]

type t = <g>
and g = <a:t>
[%%expect.error {|
Line 1, characters 10-11:
1 | type t = <g>
              ^
Error: The type constructor "g" is not yet completely defined
|}]
[%%expect.type {|
|}]

type t = int
type g = <t>
[%%expect.error {|
Line 1, characters 10-11:
1 | type g = <t>
              ^
Error: The type "int" is not an object type
|}]
[%%expect.type {|
|}]

type t = <a:int>
type g = <t; t; t;>
[%%expect.type {|
|}]

type c = <a:int; d:string>
let s:c = object method a=1; method d="123" end
[%%expect.type {|
|}]

type 'a t = < m: 'a >
type s = < int t >
module M = struct type t = < m: int > end
type u = < M.t >
type r = < a : int; < b : int > >
type e = < >
type r1 = < a : int; e >
type r2 = < a : int; < < < > > > >
[%%expect.type {|
|}]

type gg = <a:int->float; a:int>
[%%expect.error {|
Line 1, characters 27-30:
1 | type gg = <a:int->float; a:int>
                               ^^^
Error: Method "a" has type "int", which should be "int -> float"
|}]
[%%expect.type {|
|}]

type t = <a:int; b:string>
type g = <b:float; t;>
[%%expect.error {|
Line 1, characters 19-20:
1 | type g = <b:float; t;>
                       ^
Error: Method "b" has type "string", which should be "float"
|}]
[%%expect.type {|
|}]

module A = struct
  class type ['a] t1 = object method f : 'a end
end
type t = < int A.t1 >
[%%expect.type {|
|}]

type t = < int #A.t1 >
[%%expect.error {|
Line 1, characters 11-20:
1 | type t = < int #A.t1 >
               ^^^^^^^^^
Error: Illegal open object type
|}]
[%%expect.type {|
|}]

let g = fun (y : ('a * 'b)) x -> (x : < <m: 'a> ; <m: 'b> >)
[%%expect.type {|
|}]

type 'a t = <m: 'a ; m: int>
[%%expect.type {|
|}]

(* GPR#1142 *)
external reraise : exn -> 'a = "%reraise"

module M () = struct
  let f : 'a -> 'a = assert false
  let g : 'a -> 'a = raise Not_found
  let h : 'a -> 'a = reraise Not_found
  let i : 'a -> 'a = raise_notrace Not_found
end

[%%expect.type {|
|}]

(* #8550 *)
class ['a] r = let r : 'a = ref [] in object method get = r end;;
[%%expect.error {|
Line 1, characters 0-63:
1 | class ['a] r = let r : 'a = ref [] in object method get = r end;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The type of this class,
       "class ['a] r :
         object constraint 'a = '_weak2 list ref method get : 'a end",
       contains the non-generalizable type variable(s): "'_weak2".
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]

(* #8701 *)
type 'a t = 'a constraint 'a = 'b list;;
type 'a s = 'a list;;
let id x = x;;
[%%expect.type {|
|}]

let x : [ `Foo of _ s | `Foo of 'a t ] = id (`Foo []);;
[%%expect.type {|
|}]
let x : [ `Foo of 'a t | `Foo of _ s ] = id (`Foo []);;
[%%expect.type {|
|}]

(* generalize spine of inherited methods too *)

class c = object (self) method m ?(x=0) () = x method n = self#m () end;;
class d = object (self) inherit c method n' = self#m () end;;
[%%expect.type {|
|}]

(* #1132 *)
let rec foo : 'a . 'a -> 'd = fun x -> x
[%%expect.error {|
Line 1, characters 30-40:
1 | let rec foo : 'a . 'a -> 'd = fun x -> x
                                  ^^^^^^^^^^
Error: This definition has type "'b -> 'b" which is less general than
         "'a. 'a -> 'c"
|}]
[%%expect.type {|
|}]

(* #7741 *)
type 'a s = S

class type ['x] c = object
  method x : 'x list
end
[%%expect.type {|
|}]

let x : 'a c = object
  method x : 'b . 'b s list = [S]
end
[%%expect.error {|
Lines 1-3, characters 15-3:
1 | ...............object
2 |   method x : 'b . 'b s list = [S]
3 | end
Error: This expression has type "< x : 'b. 'b s list >"
       but an expression was expected of type "'a c"
       The method "x" has type "'b. 'b s list", but the expected method type was
       "'a list"
       The universal variable "'b" would escape its scope
|}]
[%%expect.type {|
|}]

type u = < m : 'a. 'a s list * (< m : 'b. 'a s list * 'c > as 'c) >
type v = < m : 'a. 'a s list * 'c > as 'c
[%%expect.type {|
|}]
let f (x : u) = (x : v)
[%%expect.error {|
Line 1, characters 17-18:
1 | let f (x : u) = (x : v)
                     ^
Error: The value "x" has type "u" but an expression was expected of type "v"
       The method "m" has type "'a s list * < m : 'b > as 'b",
       but the expected method type was "'a. 'a s list * < m : 'a. 'c > as 'c"
       The universal variable "'a" would escape its scope
|}]
[%%expect.type {|
|}]

type 'a s = private int
[%%expect.type {|
|}]
let x : 'a c = object
  method x : 'b . 'b s list = []
end
[%%expect.error {|
Lines 1-3, characters 15-3:
1 | ...............object
2 |   method x : 'b . 'b s list = []
3 | end
Error: This expression has type "< x : 'b. 'b s list >"
       but an expression was expected of type "'a c"
       The method "x" has type "'b. 'b s list", but the expected method type was
       "'a list"
       The universal variable "'b" would escape its scope
|}]
[%%expect.type {|
|}]

(* #9856 *)
let f x =
  let ref : type a . a option ref = ref None in
  ref := Some x;
  Option.get !ref
[%%expect.error {|
Line 2, characters 6-44:
2 |   let ref : type a . a option ref = ref None in
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'a option ref" which is less general than
         "'a0. 'a0 option ref"
|}]
[%%expect.type {|
|}]

type pr = { foo : 'a. 'a option ref }
let x = { foo = ref None }
[%%expect.error {|
Line 1, characters 16-24:
1 | let x = { foo = ref None }
                    ^^^^^^^^
Error: This field value has type "'b option ref" which is less general than
         "'a. 'a option ref"
|}]
[%%expect.type {|
|}]


(** #12210: turn row variable into univars under Ptyp_poly: *)

let simple: 'a. 'a -> [> `X of 'a ] -> 'a = fun default ->
  function
  | `X x -> x
  | _ -> default
[%%expect.type {|
|}]

type 'a w = Int: int w
let locally_abstract: type a. a w -> [> `X of a ] -> a = fun Int ->
  function
  | `X x -> x
  | _ -> 0
[%%expect.type {|
|}]

let nested: 'a.
  <m: 'b.
        <n:'irr.
             ('irr -> unit) * ([> `X of 'a | `Y of 'b ] -> 'a)
        >
  > -> 'a  =
  fun o -> (snd o#m#n) (`Y 0)
[%%expect.type {|
|}]

let fail: 'a . 'a -> [> `X of 'a ] -> 'a = fun x y ->
  match y with
  | `Y -> x
  | `X x -> x
[%%expect.error {|
Line 3, characters 4-6:
3 |   | `Y -> x
        ^^
Error: This pattern matches values of type "[? `Y ]"
       but a pattern was expected which matches values of type "[> `X of 'a ]"
       The second variant type is bound to the universal type variable "'b",
       it may not allow the tag(s) "`Y"
|}]
[%%expect.type {|
|}]

let fail_example_corrected: 'a . 'a -> [< `X of 'a | `Y ] -> 'a = fun x y ->
  match y with
  | `Y -> x
  | `X x -> x
[%%expect.type {|
|}]



(** Object comparison *)

let discrepancy: 'a. <x:'a; ..> -> 'a = fun o -> o#y (); o#x
[%%expect.type {|
|}]


let explicitly_quantified_row: 'a 'r. (<x:'a; ..> as 'r) -> 'a = fun o -> o#y (); o#x
[%%expect.error {|
Line 1, characters 65-85:
1 | let explicitly_quantified_row: 'a 'r. (<x:'a; ..> as 'r) -> 'a = fun o -> o#y (); o#x
                                                                     ^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'b. < x : 'b; y : unit -> 'c; .. > -> 'b"
       which is less general than "'a 'd. (< x : 'a; .. > as 'd) -> 'a"
|}]
[%%expect.type {|
|}]


(** Nested object row variables *)
class type ['a] c = object
  method m: 'b. <n:'irr. ('irr -> unit) * (<x: 'a; y: 'b; .. > -> 'a) >
end
[%%expect.error {|
Lines 1-3, characters 0-3:
1 | class type ['a] c = object
2 |   method m: 'b. <n:'irr. ('irr -> unit) * (<x: 'a; y: 'b; .. > -> 'a) >
3 | end
Error: Some type variables are unbound in this type:
         class type ['a] c =
           object
             method m :
               < n : 'irr. ('irr -> unit) * (< x : 'a; y : 'b; .. > -> 'a) >
           end
       The method "m" has type
         "'b.
           < n : 'irr.
                   ('irr -> unit) * ((< x : 'a; y : 'b; .. > as 'c) -> 'a) >"
       where "'c" is unbound
|}]
[%%expect.type {|
|}]


(** #12210: turn row variable into univars under Ptyp_poly: *)

let simple: 'a. 'a -> [> `X of 'a ] -> 'a = fun default ->
  function
  | `X x -> x
  | _ -> default
[%%expect.type {|
|}]

type 'a w = Int: int w
let locally_abstract: type a. a w -> [> `X of a ] -> a = fun Int ->
  function
  | `X x -> x
  | _ -> 0
[%%expect.type {|
|}]

let nested: 'a.
  <m: 'b.
        <n:'irr.
             ('irr -> unit) * ([> `X of 'a | `Y of 'b ] -> 'a)
        >
  > -> 'a  =
  fun o -> (snd o#m#n) (`Y 0)
[%%expect.type {|
|}]

let fail: 'a . 'a -> [> `X of 'a ] -> 'a = fun x y ->
  match y with
  | `Y -> x
  | `X x -> x
[%%expect.error {|
Line 3, characters 4-6:
3 |   | `Y -> x
        ^^
Error: This pattern matches values of type "[? `Y ]"
       but a pattern was expected which matches values of type "[> `X of 'a ]"
       The second variant type is bound to the universal type variable "'b",
       it may not allow the tag(s) "`Y"
|}]
[%%expect.type {|
|}]

let fail_example_corrected: 'a . 'a -> [< `X of 'a | `Y ] -> 'a = fun x y ->
  match y with
  | `Y -> x
  | `X x -> x
[%%expect.type {|
|}]



(** Object comparison *)

let discrepancy: 'a. <x:'a; ..> -> 'a = fun o -> o#y (); o#x
[%%expect.type {|
|}]


let explicitly_quantified_row: 'a 'r. (<x:'a; ..> as 'r) -> 'a = fun o -> o#y (); o#x
[%%expect.error {|
Line 1, characters 65-85:
1 | let explicitly_quantified_row: 'a 'r. (<x:'a; ..> as 'r) -> 'a = fun o -> o#y (); o#x
                                                                     ^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'b. < x : 'b; y : unit -> 'c; .. > -> 'b"
       which is less general than "'a 'd. (< x : 'a; .. > as 'd) -> 'a"
|}]
[%%expect.type {|
|}]


(** Nested object row variables *)
class type ['a] c = object
  method m: 'b. <n:'irr. ('irr -> unit) * (<x: 'a; y: 'b; .. > -> 'a) >
end
[%%expect.error {|
Lines 1-3, characters 0-3:
1 | class type ['a] c = object
2 |   method m: 'b. <n:'irr. ('irr -> unit) * (<x: 'a; y: 'b; .. > -> 'a) >
3 | end
Error: Some type variables are unbound in this type:
         class type ['a] c =
           object
             method m :
               < n : 'irr. ('irr -> unit) * (< x : 'a; y : 'b; .. > -> 'a) >
           end
       The method "m" has type
         "'b.
           < n : 'irr.
                   ('irr -> unit) * ((< x : 'a; y : 'b; .. > as 'c) -> 'a) >"
       where "'c" is unbound
|}]
[%%expect.type {|
|}]


(** #12210: turn row variable into univars under Ptyp_poly: *)

let simple: 'a. 'a -> [> `X of 'a ] -> 'a = fun default ->
  function
  | `X x -> x
  | _ -> default
[%%expect.type {|
|}]

type 'a w = Int: int w
let locally_abstract: type a. a w -> [> `X of a ] -> a = fun Int ->
  function
  | `X x -> x
  | _ -> 0
[%%expect.type {|
|}]

let nested: 'a.
  <m: 'b.
        <n:'irr.
             ('irr -> unit) * ([> `X of 'a | `Y of 'b ] -> 'a)
        >
  > -> 'a  =
  fun o -> (snd o#m#n) (`Y 0)
[%%expect.type {|
|}]

let fail: 'a . 'a -> [> `X of 'a ] -> 'a = fun x y ->
  match y with
  | `Y -> x
  | `X x -> x
[%%expect.error {|
Line 3, characters 4-6:
3 |   | `Y -> x
        ^^
Error: This pattern matches values of type "[? `Y ]"
       but a pattern was expected which matches values of type "[> `X of 'a ]"
       The second variant type is bound to the universal type variable "'b",
       it may not allow the tag(s) "`Y"
|}]
[%%expect.type {|
|}]

let fail_example_corrected: 'a . 'a -> [< `X of 'a | `Y ] -> 'a = fun x y ->
  match y with
  | `Y -> x
  | `X x -> x
[%%expect.type {|
|}]



(** Object comparison *)

let discrepancy: 'a. <x:'a; ..> -> 'a = fun o -> o#y (); o#x
[%%expect.type {|
|}]


let explicitly_quantified_row: 'a 'r. (<x:'a; ..> as 'r) -> 'a = fun o -> o#y (); o#x
[%%expect.error {|
Line 1, characters 65-85:
1 | let explicitly_quantified_row: 'a 'r. (<x:'a; ..> as 'r) -> 'a = fun o -> o#y (); o#x
                                                                     ^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'b. < x : 'b; y : unit -> 'c; .. > -> 'b"
       which is less general than "'a 'd. (< x : 'a; .. > as 'd) -> 'a"
|}]
[%%expect.type {|
|}]


(** Nested object row variables *)
class type ['a] c = object
  method m: 'b. <n:'irr. ('irr -> unit) * (<x: 'a; y: 'b; .. > -> 'a) >
end
[%%expect.error {|
Lines 1-3, characters 0-3:
1 | class type ['a] c = object
2 |   method m: 'b. <n:'irr. ('irr -> unit) * (<x: 'a; y: 'b; .. > -> 'a) >
3 | end
Error: Some type variables are unbound in this type:
         class type ['a] c =
           object
             method m :
               < n : 'irr. ('irr -> unit) * (< x : 'a; y : 'b; .. > -> 'a) >
           end
       The method "m" has type
         "'b.
           < n : 'irr.
                   ('irr -> unit) * ((< x : 'a; y : 'b; .. > as 'c) -> 'a) >"
       where "'c" is unbound
|}]
[%%expect.type {|
|}]
