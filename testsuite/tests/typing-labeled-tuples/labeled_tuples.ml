(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Basic expressions *)
let x = ~x:1, ~y:2

[%%expect.type {|
val x : x:int * y:int
|}];;

let z = 5
let punned = 2
let _ = ~x: 5, 2, ~z, ~(punned:int)
[%%expect.type {|
val z : int
val punned : int
- : x:int * int * z:int * punned:int
|}]

(* Basic annotations *)
let (x : x:int * y:int) = ~x:1, ~y:2
[%%expect.type {|
val x : x:int * y:int
|}]

let (x : x:int * int) = ~x:1, 2
[%%expect.type {|
val x : x:int * int
|}]

(* Incorrect annotations *)
let (x : int * int) = ~x:1, 2
[%%expect.error {|
Line 1, characters 22-29:
1 | let (x : int * int) = ~x:1, 2
                          ^^^^^^^
Error: This expression has type "x:'a * 'b"
       but an expression was expected of type "int * int"
       The first tuple element is labeled "x",
       but an unlabeled element was expected
|}]
[%%expect.type {|
|}]

let (x : x:string * int) = ~x:1, 2
[%%expect.error {|
Line 1, characters 30-31:
1 | let (x : x:string * int) = ~x:1, 2
                                  ^
Error: The constant "1" has type "int" but an expression was expected of type
         "string"
|}]
[%%expect.type {|
|}]

let (x : int * y:int) = ~x:1, 2
[%%expect.error {|
Line 1, characters 24-31:
1 | let (x : int * y:int) = ~x:1, 2
                            ^^^^^^^
Error: This expression has type "x:'a * 'b"
       but an expression was expected of type "int * y:int"
       The first tuple element is labeled "x",
       but an unlabeled element was expected
|}]
[%%expect.type {|
|}]

(* Happy case *)
let foo b = if b then
   ~a: "s", 10, ~c: "hi"
else
   ~a: "5", 10, ~c: "hi"
[%%expect.type {|
val foo : bool -> a:string * int * c:string
|}]

(* Missing label (the type vars in the error aren't ideal, but the same thing
   happens when unifying normal tuples of different lengths) *)
let foo b = if b then
   ~a: "s", 10, "hi"
else
   ~a: "5", 10, ~c: "hi"
[%%expect.error {|
Line 4, characters 3-24:
4 |    ~a: "5", 10, ~c: "hi"
       ^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "a:string * int * c:'a"
       but an expression was expected of type "a:string * int * string"
       The first tuple element is labeled "c",
       but an unlabeled element was expected
|}]
[%%expect.type {|
|}]

(* Missing labeled component *)
let foo b = if b then
   ~a: "s", 10
else
   ~a: "5", 10, ~c: "hi"
[%%expect.error {|
Line 4, characters 3-24:
4 |    ~a: "5", 10, ~c: "hi"
       ^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "a:'a * 'b * c:'c"
       but an expression was expected of type "a:string * int"
|}]
[%%expect.type {|
|}]

(* Wrong label *)
let foo b = if b then
   ~a: "s", 10, ~b: "hi"
else
   ~a: "5", 10, ~c: "hi"
[%%expect.error {|
Line 4, characters 3-24:
4 |    ~a: "5", 10, ~c: "hi"
       ^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "a:string * int * c:'a"
       but an expression was expected of type "a:string * int * b:string"
       Labels "c" and "b" do not match
|}]
[%%expect.type {|
|}]

(* Repeated labels *)
type t = x:int * bool * x:int
[%%expect.error {|
Line 1, characters 9-29:
1 | type t = x:int * bool * x:int
             ^^^^^^^^^^^^^^^^^^^^
Error: This tuple type has two labels named "x"
|}]
[%%expect.type {|
|}]

let _ = 1, ~x:2, 3, ~x:4
[%%expect.error {|
Line 1, characters 8-24:
1 | let _ = 1, ~x:2, 3, ~x:4
            ^^^^^^^^^^^^^^^^
Error: This tuple expression has two labels named "x"
|}]
[%%expect.type {|
|}]

let f (a, ~x, b, ~x:c) = ()
[%%expect.error {|
Line 1, characters 6-22:
1 | let f (a, ~x, b, ~x:c) = ()
          ^^^^^^^^^^^^^^^^
Error: This tuple pattern has two labels named "x"
|}]
[%%expect.type {|
|}]

(* Types in function argument/return *)
let default = ~x: 1, ~y: 2
let choose_pt replace_with_default pt =
   if replace_with_default then
      default
   else
      pt
[%%expect.type {|
val default : x:int * y:int
val choose_pt : bool -> (x:int * y:int) -> x:int * y:int
|}]

(* Application happy case *)
let a = choose_pt true (~x: 5, ~y: 6)
[%%expect.type {|
val a : x:int * y:int
|}]

(* Wrong order *)
let a = choose_pt true (~y: 6, ~x: 5)
[%%expect.error {|
Line 1, characters 23-37:
1 | let a = choose_pt true (~y: 6, ~x: 5)
                           ^^^^^^^^^^^^^^
Error: This expression has type "y:'a * x:'b"
       but an expression was expected of type "x:int * y:int"
       Labels "y" and "x" do not match
|}]
[%%expect.type {|
|}]

(* Mutually-recursive definitions *)
let rec a = 1, ~lbl:b
and b = 2, ~lbl:a
[%%expect.error {|
Line 2, characters 16-17:
2 | and b = 2, ~lbl:a
                    ^
Error: The value "a" has type "int * lbl:(int * lbl:'a)"
       but an expression was expected of type "'a"
       The type variable "'a" occurs inside "int * lbl:(int * lbl:'a)"
|}]
[%%expect.type {|
|}]

let rec l = ~lbl: 5, ~lbl2: 10 :: l
[%%expect.type {|
val l : (lbl:int * lbl2:int) list
|}]

(* Tuple containing labeled tuples *)
let tup = (~a:1, ~b:2), (~b:3, ~a:4), 5
[%%expect.type {|
val tup : (a:int * b:int) * (b:int * a:int) * int
|}]

(* Polymorphic variant containing labeled tuple *)
let a = `Some (~a: 1, ~b:2, 3)
[%%expect.type {|
val a : [> `Some of a:int * b:int * int ]
|}]

(* List of labeled tuples *)
let lst = ~a: 1, ~b: 2 :: []
[%%expect.type {|
val lst : (a:int * b:int) list
|}]

(* Ref of labeled tuple *)
let x = ref (~x:"hello", 5)
[%%expect.type {|
val x : (x:string * int) ref
|}]

(* Polymorphic record containing a labeled tuple *)
type 'a box = {thing: 'a}
let boxed = {thing = "hello", ~x:5}
[%%expect.type {|
type 'a box = { thing : 'a; }
val boxed : (string * x:int) box
|}]

(* Punned tuple components with type annotations. *)
let x = 42
let y = "hi"

let z = ~x, ~(y:string);;
[%%expect.type {|
val x : int
val y : string
val z : x:int * y:string
|}];;

let z = ~(x:int), ~y:"baz";;
[%%expect.type {|
val z : x:int * y:string
|}];;

let z = ~(x:string), ~y:"baz";;
[%%expect.error {|
Line 1, characters 10-11:
1 | let z = ~(x:string), ~y:"baz";;
              ^
Error: The value "x" has type "int" but an expression was expected of type "string"
|}]
[%%expect.type {|
|}];;

(* Take a [a:'a * b:'a] and an int, and returns a
   [swapped:[a:'a * b:'a] * same:bool].
   The swapped component is the input with the [a] and [b] components swapped
   as many times as the input int. The second component is whether the first
   equals the input. *)
let rec swap (~a, ~b) =
   function
   | 0 -> ~swapped:(~a, ~b), ~same:true
   | n -> swap' (~a:b, ~b:a) (n-1)
and swap' (~a, ~b) =
   function
   | 0 -> ~swapped:(~a, ~b), ~same:false
   | n -> swap (~a:b, ~b:a) (n-1)
[%%expect.type {|
val swap : (a:'a * b:'a) -> int -> swapped:(a:'a * b:'a) * same:bool
val swap' : (a:'a * b:'a) -> int -> swapped:(a:'a * b:'a) * same:bool
|}]

let foobar = swap (~a:"foo", ~b:"bar") 86
let barfoo = swap (~a:"foo", ~b:"bar") 87
[%%expect.type {|
val foobar : swapped:(a:string * b:string) * same:bool
val barfoo : swapped:(a:string * b:string) * same:bool
|}]

(* Labeled tuple type annotations *)
(* Bad type *)
let x: string * a:int * int = ~lbl:5, "hi"
[%%expect.error {|
Line 1, characters 30-42:
1 | let x: string * a:int * int = ~lbl:5, "hi"
                                  ^^^^^^^^^^^^
Error: This expression has type "lbl:'a * 'b"
       but an expression was expected of type "string * a:int * int"
|}]
[%%expect.type {|
|}]

(* Well-typed *)
let x: string * a:int * int = "hi", ~a:1, 2
[%%expect.type {|
val x : string * a:int * int
|}]

(* Function type *)
let mk_x : (foo:unit * bar:unit) -> string * a:int * int = fun _ -> x
[%%expect.type {|
val mk_x : (foo:unit * bar:unit) -> string * a:int * int
|}]

let x = mk_x (~foo:(), ~bar:())
[%%expect.type {|
val x : string * a:int * int
|}]

(* Labeled tuples in records *)

type bad_t = {x : lbl:bad_type * int}
[%%expect.error {|
Line 1, characters 22-30:
1 | type bad_t = {x : lbl:bad_type * int}
                          ^^^^^^^^
Error: Unbound type constructor "bad_type"
Hint:              Did you mean "bad_t"?
|}]
[%%expect.type {|
|}]

type tx = { x : foo:int * bar:int }
type tx_unlabeled = { x : int * int }
[%%expect.type {|
type tx = { x : foo:int * bar:int; }
type tx_unlabeled = { x : int * int; }
|}]


let _ = { x = ~foo:1, ~bar:2}
[%%expect.error {|
Line 1, characters 14-28:
1 | let _ = { x = ~foo:1, ~bar:2}
                  ^^^^^^^^^^^^^^
Error: This expression has type "foo:'a * bar:'b"
       but an expression was expected of type "int * int"
       The first tuple element is labeled "foo",
       but an unlabeled element was expected
|}]
[%%expect.type {|
|}]

let _ : tx = { x = ~foo:1, ~bar:2 }
[%%expect.type {|
- : tx
|}]

let _ : tx = {x = 1, ~bar:2}
[%%expect.error {|
Line 1, characters 18-27:
1 | let _ : tx = {x = 1, ~bar:2}
                      ^^^^^^^^^
Error: This expression has type "'a * bar:'b"
       but an expression was expected of type "foo:int * bar:int"
       A label "foo" was expected
|}]
[%%expect.type {|
|}]

let _ : tx = { x = ~foo:1, 2}
[%%expect.error {|
Line 1, characters 19-28:
1 | let _ : tx = { x = ~foo:1, 2}
                       ^^^^^^^^^
Error: This expression has type "foo:int * 'a"
       but an expression was expected of type "foo:int * bar:int"
       A label "bar" was expected
|}]
[%%expect.type {|
|}]

let _ : tx = { x = 1, 2}
[%%expect.error {|
Line 1, characters 19-23:
1 | let _ : tx = { x = 1, 2}
                       ^^^^
Error: This expression has type "'a * 'b"
       but an expression was expected of type "foo:int * bar:int"
       A label "foo" was expected
|}]
[%%expect.type {|
|}]

let _ = { x = 1, 2 }
[%%expect.type {|
- : tx_unlabeled
|}]

(* Module inclusion *)

module IntString : sig
   type t
   val mk : (x: int * string) -> t
   val unwrap : t -> x:int * string
end = struct
  type t = string * x:int
  let mk (~x, s) = s, ~x
  let unwrap (s, ~x) = ~x, s
end
[%%expect.type {|
module IntString :
  sig
    type t
    val mk : (x:int * string) -> t
    val unwrap : t -> x:int * string
  end
|}]

module Stringable = struct
   module type Has_unwrap = sig
      type t
      val unwrap : t -> x: int * string
   end

   module type Has_to_string = sig
      include Has_unwrap
      val to_string : t -> string
   end

   module Make (M : Has_unwrap) : Has_to_string with type t := M.t = struct
      include M
      let to_string int_string =
         let (~x, s) = unwrap int_string in
         (Int.to_string x) ^ " " ^ s
   end
end
[%%expect.type {|
module Stringable :
  sig
    module type Has_unwrap = sig type t val unwrap : t -> x:int * string end
    module type Has_to_string =
      sig
        type t
        val unwrap : t -> x:int * string
        val to_string : t -> string
      end
    module Make :
      functor (M : Has_unwrap) ->
        sig
          val unwrap : M.t -> x:int * string
          val to_string : M.t -> string
        end
  end
|}]

module StringableIntString = struct
  module T = struct
    include IntString
  end
  include T
  include Stringable.Make(T)
end
[%%expect.type {|
module StringableIntString :
  sig
    module T :
      sig
        type t = IntString.t
        val mk : (x:int * string) -> t
        val unwrap : t -> x:int * string
      end
    type t = IntString.t
    val mk : (x:int * string) -> t
    val unwrap : T.t -> x:int * string
    val to_string : T.t -> string
  end
|}]

let _ = StringableIntString.to_string (StringableIntString.mk (~x:1, "hi"))
[%%expect.type {|
- : string
|}]

module M : sig
  val f : (x:int * string) -> x:int * string
  val mk : unit -> x:bool * y:string
end = struct
  let f x = x
  let mk () = ~x:false, ~y:"hi"
end

(* Module inclusion failure *)
module X_int_int = struct
   type t = x:int * int
end
[%%expect.type {|
module M :
  sig
    val f : (x:int * string) -> x:int * string
    val mk : unit -> x:bool * y:string
  end
module X_int_int : sig type t = x:int * int end
|}]

module Y_int_int : sig
   type t = y:int * int
end = struct
   include X_int_int
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |    include X_int_int
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = x:int * int end
       is not included in
         sig type t = y:int * int end
       Type declarations do not match:
         type t = x:int * int
       is not included in
         type t = y:int * int
       The type "x:int * int" is not equal to the type "y:int * int"
|}]
[%%expect.type {|
|}]

module Int_int : sig
   type t = int * int
end = X_int_int
[%%expect.error {|
Line 3, characters 6-15:
3 | end = X_int_int
          ^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig type t = x:int * int end
       is not included in
         sig type t = int * int end
       Type declarations do not match:
         type t = x:int * int
       is not included in
         type t = int * int
       The type "x:int * int" is not equal to the type "int * int"
|}]
[%%expect.type {|
|}]

(* Recursive modules *)
module rec Tree : sig
   type t = Leaf of string | Branch of string * TwoTrees.t
   val in_order : t -> string list
end = struct
   type t = Leaf of string | Branch of string * TwoTrees.t
   let rec in_order = function
   | Leaf s -> [s]
   | Branch (s, (~left, ~right)) -> (in_order left) @ [s] @ (in_order right)
end
and TwoTrees : sig
   type t = left:Tree.t * right:Tree.t
end = struct
   type t = left:Tree.t * right:Tree.t
end
[%%expect.type {|
module rec Tree :
  sig
    type t = Leaf of string | Branch of string * TwoTrees.t
    val in_order : t -> string list
  end
and TwoTrees : sig type t = left:Tree.t * right:Tree.t end
|}]

let leaf s = Tree.Leaf s
let tree_abc = Tree.Branch ("b", (~left:(leaf "a"), ~right:(leaf "c")))
let tree_abcde = Tree.Branch ("d", (~left:tree_abc, ~right:(leaf "e")))
let _ = Tree.in_order tree_abcde
[%%expect.type {|
val leaf : string -> Tree.t
val tree_abc : Tree.t
val tree_abcde : Tree.t
- : string list
|}]

(* Motivating example *)
let sum_and_product ints =
  let init = ~sum:0, ~product:1 in
  List.fold_left (fun (~sum, ~product) elem ->
    let sum = elem + sum in
    let product = elem * product in
    ~sum, ~product
  ) init ints
let _ = sum_and_product [1;2;3;4]
let _ = sum_and_product [1;-10;2;]
[%%expect.type {|
val sum_and_product : int list -> sum:int * product:int
- : sum:int * product:int
- : sum:int * product:int
|}]
