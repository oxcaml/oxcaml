(* TEST
   flags = "-extension-universe alpha -w -181-220";
   include stdlib_upstream_compatible;
   include stdlib_stable;
   expect;
*)

(* There should be examples of all Jane Street syntax here. This file can
   thus additionally serve as a cheap-and-cheerful documentation for all of
   our features. *)

(* This file is three tests in one!
    - It's an expect-test, run in the normal way.
    - It is processed by [test.ml] (in this same directory) to make sure that Pprintast round-trips.
    - It is processed by [test_ppx.ml] (in this same directory) to make sure that ppxes run properly
      on examples of Jane Street syntax.
*)

(***********)
(* Layouts *)

let f (type a : immediate) (x : a) = x;;
let f (type (a : immediate)) (x : a) = x;;
let f (type (a : immediate) (b : immediate)) (x : a) = x;;
let f (type (a : immediate) (b : immediate) c) (x : a) = x;;

[%%expect{|
val f : ('a : immediate). 'a -> 'a = <fun>
val f : ('a : immediate). 'a -> 'a = <fun>
val f : ('a : immediate). 'a -> 'a = <fun>
val f : ('a : immediate). 'a -> 'a = <fun>
|}]

let f y (type a : immediate) (x : a) = x;;
let f y (type (a : immediate)) (x : a) = x;;
let f y (type (a : immediate) (b : immediate)) (x : a) = x;;

[%%expect{|
val f : 'b ('a : immediate). 'b -> 'a -> 'a = <fun>
val f : 'b ('a : immediate). 'b -> 'a -> 'a = <fun>
val f : 'b ('a : immediate). 'b -> 'a -> 'a = <fun>
|}]

let f y (type a : immediate) = y;;
let f y (type (a : immediate)) = y;;
let f y (type (a : immediate) (b : immediate)) = y;;
let f y (type (a : immediate) (b : immediate) c) = y;;

[%%expect{|
val f : 'a -> 'a = <fun>
val f : 'a -> 'a = <fun>
val f : 'a -> 'a = <fun>
val f : 'a -> 'a = <fun>
|}]

(* Just newtypes, no value parameters *)
let f (type a : immediate) (type b : immediate)
      (type (c : immediate) (d : immediate))
  = ();;

[%%expect{|
val f : unit = ()
|}]

module type S_for_layouts = sig
  type t : float64

  type variant = A : ('a : immediate). 'a -> variant

  val f1: ('a : float64) ('b : immediate) 'c . 'a -> 'b -> 'c
  val f2: ('a : float64) 'b ('c : bits64) . 'a -> 'b -> 'c
  val f3: 'a 'b ('c : word) . 'a -> 'b -> 'c
end;;

[%%expect{|
module type S_for_layouts =
  sig
    type t : float64
    type variant = A : ('a : immediate). 'a -> variant
    val f1 : ('a : float64) ('b : immediate) 'c. 'a -> 'b -> 'c
    val f2 : ('a : float64) 'b ('c : bits64). 'a -> 'b -> 'c
    val f3 : 'a 'b ('c : word). 'a -> 'b -> 'c
  end
|}]

type ('a : immediate) for_layouts = 'a;;

let f : ('a : float64) -> (_ : bits64) -> 'a = fun x _ -> x
let f : ('a : float64). 'a -> 'a = fun x -> x
let f : (('a : float64). 'a -> 'a) -> int = fun _ -> 5
let f : (unit as (_ : immediate)) -> unit = fun () -> ()

[%%expect{|
type ('a : immediate) for_layouts = 'a
val f : ('a : float64) ('b : bits64). 'a -> 'b -> 'a = <fun>
val f : ('a : float64). 'a -> 'a = <fun>
val f : (('a : float64). 'a -> 'a) -> int = <fun>
val f : unit -> unit = <fun>
|}]

type (_ : any) ignore = K1
type t = ..
type t += K : ('a : float64). 'a ignore -> t

[%%expect{|
type (_ : any) ignore = K1
type t = ..
type t += K : ('a : float64). 'a ignore -> t
|}]

type t1 : any
type t2 : any mod separable
type t3 : value_or_null
type t4 : value
type t5 : void
type t6 : immediate64
type t7 : immediate
type t8 : float64
type t9 : float32
type t10 : word
type t11 : bits32
type t12 : bits64

[%%expect{|
type t1 : any
type t2 : any separable
type t3 : value_or_null
type t4
type t5 : void
type t6 : immediate64
type t7 : immediate
type t8 : float64
type t9 : float32
type t10 : word
type t11 : bits32
type t12 : bits64
|}]

type ('a, 'b : float64, 'c : any) t13

[%%expect{|
type ('a, 'b : float64, 'c : any) t13
|}]

(* testing line break *)
type ('a, 'b : float64, 'c : any, 'd, 'e, 'f, 'g, 'h, 'i, 'j : bits64, 'k, 'l, 'm) t14

[%%expect{|
type ('a, 'b : float64, 'c : any, 'd, 'e, 'f, 'g, 'h, 'i, 'j : bits64, 'k,
      'l, 'm)
     t14
|}]

(* non-trivial values: scannable axis annotations *)

type t15 : any non_pointer
type t16 : value non_pointer
type t17 : value & value non_pointer
type t17b : (value & value) non_pointer
[%%expect{|
type t15 : any non_pointer
type t16 : value non_pointer
type t17 : value & value non_pointer
Line 4, characters 28-39:
4 | type t17b : (value & value) non_pointer
                                ^^^^^^^^^^^
Warning 184 [ignored-kind-modifier]: The kind modifier "non_pointer" has no effect on the kind "value & value".

type t17b : value & value
|}]

type t17c : value & bits16 inherit
[%%expect{|
type t17c : value & bits16 inherit
|}]

type ('a : value mod external_ stateless many unyielding non_float) t18 =
  ('a : value mod immutable global)
[%%expect{|
type ('a : (value mod everything) non_float) t18 = 'a
|}]

type t = #(int * float#)

let f xs = match xs with
  | #(x1, (y1 : float#)) -> #(x1, y1)

[%%expect{|
type t = #(int * float#)
val f : #('a * float#) -> #('a * float#) = <fun>
|}]

module M = struct
  type 'a t = 'a or_null [@@or_null_reexport]
end
let x () = #( M.Null, M.This "hi" )

[%%expect{|
module M :
  sig type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport] end @@
  stateless
val x : unit -> #('a M.t * string M.t) = <fun>
|}]

module Or_null_names = struct
  type 'a t = Nope | Yep of 'a [@@or_null]
end
let y () = #( Or_null_names.Nope, Or_null_names.Yep "hi" )

[%%expect{|
module Or_null_names : sig type 'a t = Nope | Yep of 'a [@@or_null] end @@
  stateless
val y : unit -> #('a Or_null_names.t * string Or_null_names.t) = <fun>
|}]

external id : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]

[%%expect{|
external id : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
|}]

type packed1 = T1 : ('a : float64). 'a -> packed1

let f1 p =
  match p with
  | T1 (type (a : float64)) (_ : a) -> ()

let f1_no_parens p =
  match p with
  | T1 (type a : float64) (_ : a) -> ()

type packed2 = T2 : 'a 'b. 'a * 'b -> packed2

let f2 p =
  match p with
  | T2 (type (a : value) b) (_ : a * b) -> ()

let f3 p =
  match p with
  | T2 (type a (b : value)) (_ : a * b) -> ()

let f4 p =
  match p with
  | T2 (type (a : value) (b : value)) (_ : a * b) -> ()
[%%expect{|
type packed1 = T1 : ('a : float64). 'a -> packed1
val f1 : packed1 -> unit = <fun>
val f1_no_parens : packed1 -> unit = <fun>
type packed2 = T2 : 'a * 'b -> packed2
val f2 : packed2 -> unit = <fun>
val f3 : packed2 -> unit = <fun>
val f4 : packed2 -> unit = <fun>
|}]

(* This needs to be printed with a space after "float#" because of how
   identifiers ending in "#" are parsed. *)
let f () = fun () : float# -> #0.
[%%expect{|
val f : unit -> unit -> float# = <fun>
|}]

(******************)
(* Comprehensions *)

(* simple range *)
let nums = [: x for x = 0 to 100 :];;
let nums = [| x for x = 0 to 100 |];;
let nums = [  x for x = 0 to 100   ];;

[%%expect{|
val nums : int iarray =
  [:0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 14; 15; 16; 17; 18; 19; 20;
    21; 22; 23; 24; 25; 26; 27; 28; 29; 30; 31; 32; 33; 34; 35; 36; 37; 38;
    39; 40; 41; 42; 43; 44; 45; 46; 47; 48; 49; 50; 51; 52; 53; 54; 55; 56;
    57; 58; 59; 60; 61; 62; 63; 64; 65; 66; 67; 68; 69; 70; 71; 72; 73; 74;
    75; 76; 77; 78; 79; 80; 81; 82; 83; 84; 85; 86; 87; 88; 89; 90; 91; 92;
    93; 94; 95; 96; 97; 98; 99; 100:]
val nums : int array =
  [|0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 14; 15; 16; 17; 18; 19; 20;
    21; 22; 23; 24; 25; 26; 27; 28; 29; 30; 31; 32; 33; 34; 35; 36; 37; 38;
    39; 40; 41; 42; 43; 44; 45; 46; 47; 48; 49; 50; 51; 52; 53; 54; 55; 56;
    57; 58; 59; 60; 61; 62; 63; 64; 65; 66; 67; 68; 69; 70; 71; 72; 73; 74;
    75; 76; 77; 78; 79; 80; 81; 82; 83; 84; 85; 86; 87; 88; 89; 90; 91; 92;
    93; 94; 95; 96; 97; 98; 99; 100|]
val nums : int list =
  [0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 14; 15; 16; 17; 18; 19; 20;
   21; 22; 23; 24; 25; 26; 27; 28; 29; 30; 31; 32; 33; 34; 35; 36; 37; 38;
   39; 40; 41; 42; 43; 44; 45; 46; 47; 48; 49; 50; 51; 52; 53; 54; 55; 56;
   57; 58; 59; 60; 61; 62; 63; 64; 65; 66; 67; 68; 69; 70; 71; 72; 73; 74;
   75; 76; 77; 78; 79; 80; 81; 82; 83; 84; 85; 86; 87; 88; 89; 90; 91; 92;
   93; 94; 95; 96; 97; 98; 99; 100]
|}]

(* simple in-comprehension *)
let nums = [: x for x in [: 1; 2; 3 :] :];;
let nums = [| x for x in [| 1; 2; 3 |] |];;
let nums = [  x for x in [  1; 2; 3  ]  ];;

[%%expect{|
val nums : int iarray = [:1; 2; 3:]
val nums : int array = [|1; 2; 3|]
val nums : int list = [1; 2; 3]
|}]

(* complex comprehension *)
let nums = [: x + y
    for x in [: 1; 2; 3 :]
    for y in [: 4; 5; 6 :]
    when x + y > 6
:];;

let nums = [| x + y
    for x in [| 1; 2; 3 |]
    for y in [| 4; 5; 6 |]
    when x + y > 6
|];;

let nums = [  x + y
    for x in [ 1; 2; 3 ]
    for y in [ 4; 5; 6 ]
    when x + y > 6
];;

let nums = [| n, m, x
    for n = 1 to 10
    and m = 5 downto 0
    when (n + m) mod 3 = 0
    for x in [| 1 + m; 2; 3 |]
    when (n + m + x) mod 2 = 0
  |];;

[%%expect{|
val nums : int iarray = [:7; 7; 8; 7; 8; 9:]
val nums : int array = [|7; 7; 8; 7; 8; 9|]
val nums : int list = [7; 7; 8; 7; 8; 9]
val nums : (int * int * int) array =
  [|(1, 5, 6); (1, 5, 2); (1, 2, 3); (1, 2, 3); (2, 4, 2); (2, 1, 3);
    (3, 3, 4); (3, 3, 2); (3, 0, 1); (3, 0, 3); (4, 5, 3); (4, 2, 2);
    (5, 4, 5); (5, 4, 3); (5, 1, 2); (5, 1, 2); (6, 3, 3); (6, 0, 2);
    (7, 5, 6); (7, 5, 2); (7, 2, 3); (7, 2, 3); (8, 4, 2); (8, 1, 3);
    (9, 3, 4); (9, 3, 2); (9, 0, 1); (9, 0, 3); (10, 5, 3); (10, 2, 2)|]
|}]

(* User-written attributes *)
let nums =
  ([(x[@test.attr1]) for (x[@test.attr2]) in ([][@test.attr3])] [@test.attr4]);;

[%%expect{|
val nums : 'a list = []
|}]

(*********)
(* Modes *)

(* parameters, in the order specified by [labeled_simple_pattern] in [parser.mly] *)
let f ?(x @ once portable = 42)
      ?(x : int @ once portable = 42)
      ?(x : ('a -> 'a) @ once portable = fun x -> x)
      ?(x : ('a : any) 'b . 'a @ once portable = assert false)
      ?(x : ('a : any) 'b . 'a -> 'b @ once portable = assert false)
      ?(x : ('a : any) 'b . ('a -> 'b) @ once portable = assert false)

      ?x:((y, z) @ once portable = 42)
      ?x:((y, z) : int @ once portable = 42)
      ?x:((y, z) : ('a -> 'a) @ once portable = 42)
      ?x:((y, z) : ('a : any) 'b . 'a @ once portable = 42)
      ?x:((y, z) : ('a : any) 'b . 'a -> 'b @ once portable = 42)
      ?x:((y, z) : ('a : any) 'b . ('a -> 'b) @ once portable = 42)

      ~(x @ once portable)
      ~(x : int @ once portable)
      ~(x : ('a -> 'a) @ once portable)
      ~(x : ('a : any) 'b . 'a @ once portable)
      ~(x : ('a : any) 'b . 'a -> 'b @ once portable)
      ~(x : ('a : any) 'b . ('a -> 'b) @ once portable)

      ~x:((y, z) @ once portable)
      ~x:((y, z) : int @ once portable)
      ~x:((y, z) : ('a -> 'a) @ once portable)
      ~x:((y, z) : ('a : any) 'b . 'a @ once portable)
      ~x:((y, z) : ('a : any) 'b . ('a -> 'b) @ once portable)
      ~x:((y, z) : ('a : any) 'b . 'a -> 'b @ once portable)

      ((y, z) @ once portable)
      ((y, z) : int @ once portable)
      ((y, z) : ('a -> 'a) @ once portable)
      ((y, z) : ('a : any) 'b . 'a @ once portable)
      ((y, z) : ('a : any) 'b . ('a -> 'b) @ once portable)
      ((y, z) : ('a : any) 'b . 'a -> 'b @ once portable)

      = ();;

(* This file is only about syntax - type error is fine *)
[%%expect{|
Line 4, characters 8-46:
4 |       ?(x : ('a : any) 'b . 'a @ once portable = assert false)
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Optional parameters cannot be polymorphic
|}]

(* bindings, in the order specified by [let_binding_body_no_punning] in [parser.mly] *)
let g () =
  let (f @ local unique) = 42 in
  let (f @ local unique) a b @ once portable = 42 in
  let (f @ local unique) a b : int @ once portable = 42 in
  let (f @ local unique) a b : (int -> int) @ once portable = 42 in

  let a @ once portable = 42 in
  let a : int @ once portable = 42 in
  let a : (int -> int) @ once portable = 42 in

  let a : ('a : any) 'b. 'a @ once portable = 42 in
  let a : ('a : any) 'b. 'a -> 'a @ once portable = 42 in
  let a : ('a : any) 'b. ('a -> 'a) @ once portable = 42 in

  let a : type (a : any) b. int @ once portable = 42 in
  let a : type (a : any) b. a -> b @ once portable = 42 in
  let a : type (a : any) b. (a -> b) @ once portable = 42 in

  let (a, b) @ once portable = 42 in
  let (a, b) : int @ once portable = 42 in
  let (a, b) : (int -> int) @ once portable = 42 in

  () ;;

[%%expect{|
Line 5, characters 62-64:
5 |   let (f @ local unique) a b : (int -> int) @ once portable = 42 in
                                                                  ^^
Error: The constant "42" has type "int" but an expression was expected of type
         "int -> int"
|}]

(* expressions *)
let g () = exclave_
  let _f = (() : _ @ unique once) in
  let _f = (() : @ unique once) in
  let _f x y @ local unique = exclave_ (x + y : _ @ once unique) in
  let _f x y @ local unique = exclave_ (x + y : @ once unique) in
  (() : _ @ unique once);
  (() : @ unique once);;

[%%expect{|
val g : unit -> unit @ local once = <fun>
|}]

(* type declarations *)
type record =
  { field1 : int @@ global portable contended
  ; normal_field : int
  };;

[%%expect{|
type record = {
  field1 : int @@ global portable contended;
  normal_field : int;
}
|}]

type 'a parameterized_record =
  { field1 : 'a @@ global portable contended
  ; normal_field : 'a
  };;

type t =
  | Foo of int @@ global * int
  | Foo1 of int @@ portable contended * int
  | Foo2 of int @@ global * int @@ portable contended
  | Foo3 of int * int @@ portable contended
  | Foo4 of (int * int) @@ portable contended

[%%expect{|
type 'a parameterized_record = {
  field1 : 'a @@ global portable contended;
  normal_field : 'a;
}
type t =
    Foo of int @@ global * int
  | Foo1 of int @@ portable contended * int
  | Foo2 of int @@ global * int @@ portable contended
  | Foo3 of int * int @@ portable contended
  | Foo4 of (int * int) @@ portable contended
|}]

(* arrow types *)
type fn = int @ portable contended -> int @ portable contended ;;
type nested_fn = (int @ portable once -> int @ portable once) @ portable once -> int @ portable once;;
type ('a, 'b) labeled_fn =
  a:'a @ unique portable contended -> ?b:'b @ once portable contended ->  'a @ contended portable-> (int -> 'b @ unique once) @ portable;;
type typvar_fn =
  a:('a 'b. 'a) @ unique portable contended -> unit

[%%expect{|
type fn = int @ portable contended -> int @ portable contended
type nested_fn =
    (int @ once portable -> int @ once portable) @ once portable ->
    int @ once portable
type ('a, 'b) labeled_fn =
    a:'a @ unique portable contended ->
    ?b:'b @ once portable contended ->
    'a @ portable contended -> (int -> 'b @ once unique) @ portable
type typvar_fn = a:('a. 'a) @ unique portable contended -> unit
|}]

module type S_for_mode_polymorphism = sig
  val variable : 'a @ 'm -> 'a @ 'm
  val bounds : 'a @ [< 'm & 'n] -> 'a @ [> 'm | 'n]
  val constants : 'a @ [< portable many] -> 'a @ [> local once]
  val combined : 'a @ [< 'm & portable > 'n | dynamic] -> 'a @ [> 'm]
  val past : 'a @ [< past('m)] -> 'a @ [> past('m)]
  val modified :
    'a @ [< 'm mod portable contended & past('n) mod global] ->
    'a @ [> 'm mod many aliased | past('n) mod local]
  val close :
    'a @ [< 'm] ->
    ('b @ 'n -> 'a @ [> 'm]) @
      [> close('m) mod portable | close('n) | local once]
end

[%%expect{|
Line 6, characters 21-25:
6 |   val past : 'a @ [< past('m)] -> 'a @ [> past('m)]
                         ^^^^
Error: The mode morphism "past" is not yet supported.
|}]

module type Mixed_mode_annotations = sig
  val f : 'a @ portable many 'm contended 'n [< 'o] -> unit
end

[%%expect{|
Line 2, characters 15-23:
2 |   val f : 'a @ portable many 'm contended 'n [< 'o] -> unit
                   ^^^^^^^^
Error: Constant modes and mode variables cannot be mixed in a mode annotation.
|}]

(* kitchen sink, with new @ syntax *)
let f ~(x1 @ many)
      ~(x2 : string @ local)
      ~(x3 : (string -> string) @ local)
      ~(x4 : 'a. ('a -> 'a) @ local)
      ~(x9 : 'a. 'a @ local)
      ~(x5 @ local)
      ~x6:((true | false) @ many)
      ~x7:((true | false) : bool @ many)
      ~x8:(() @ local)
      (_ : string @ global)
      (_ @ local) =
  exclave_
  let x9 @ local = "hi" in
  let x10 : string @ global = "hi" in
  let x11 : int array @ contended = [| |] in
  let x12 : type a b c. (a -> (b -> a) @ local) @ local many = fun x _ -> x in
  let (x13 @ global) = "hi" in
  let (x14 @ local) y z = y + z in
  let (x15 @ local) y z : int = y + z in
  (* NO: let (x15 @ local) y z : int @@ local = y + z in *)
  let _ = ("hi" : string @ global) in
  stack_ (x1, x2, x3, x4, x5, x9, x10, x11, x12, x13, x14, x15)

[%%expect{|
val f :
  x1:'b ->
  x2:string @ local ->
  x3:(string -> string) @ local ->
  x4:('a. 'a -> 'a) @ local ->
  x9:('a. 'a) @ local ->
  x5:'c @ local ->
  x6:bool ->
  x7:bool ->
  x8:unit @ local ->
  string ->
  'd @ local ->
  'b * string * (string -> string) * ('e -> 'e) * 'c * string * string *
  int array * ('f -> ('g -> 'f) @ local) * string *
  (int -> (int -> int) @ local) * (int -> (int -> int) @ local) @ local
  contended = <fun>
|}]

let f1 (_ @ local) = ()
let f2 () = let x @ local = [1; 2; 3] in f1 x [@nontail]

[%%expect{|
val f1 : 'a @ local -> unit = <fun>
val f2 : unit -> unit = <fun>
|}]

module type S = sig @@ portable contended
  module type S0 = sig @@ portable contended
    val x1 : string -> string @@ local
    val x2 : string -> string @@ portable
    val x3 : string -> string @@ nonportable
  end
  include S0 @@ portable many local
end

[%%expect{|
module type S =
  sig
    module type S0 =
      sig
        val x1 : string -> string @@ portable contended
        val x2 : string -> string @@ portable contended
        val x3 : string -> string @@ contended
      end
    val x1 : string -> string @@ many portable contended
    val x2 : string -> string @@ many portable contended
    val x3 : string -> string @@ many portable contended
  end
|}]

external x4 : string -> string @@ portable many = "%identity"

[%%expect{|
external x4 : string -> string @@ portable = "%identity"
|}]

type t =
  | K1 of string @@ global * (float -> float) @@ many * string
  | K2 : string @@ global * (float -> float) @@ many * string -> t

type t = { x : string @@ global
         ; mutable y : float -> float @@ many
         ; z : string @@ many }

type t1 = { mutable x : float
          ; mutable f : float -> float }

type t2 = { mutable x : float @@ local once
          ; mutable f : float -> float @@ local once }

[%%expect{|
type t =
    K1 of string @@ global * (float -> float) @@ many * string
  | K2 : string @@ global * (float -> float) @@ many * string -> t
type t = {
  x : string @@ global;
  mutable y : float -> float;
  z : string @@ many;
}
type t1 = { mutable x : float; mutable f : float -> float; }
type t2 = {
  mutable x : float @@ local once;
  mutable f : float -> float @@ local once;
}
|}]

let f1 (x @ local) (f @ once) : t1 = exclave_ { x; f }

[%%expect{|
Line 1, characters 48-49:
1 | let f1 (x @ local) (f @ once) : t1 = exclave_ { x; f }
                                                    ^
Error: This value is "local"
       but is expected to be "global"
         because it is the field "x" (with some modality) of the record at line 1, characters 46-54.
|}]

let f2 (x @ local) (f @ once) : t2 = exclave_ { x; f }

[%%expect{|
val f2 : float @ local -> (float -> float) @ once -> t2 @ local once = <fun>
|}]


module type S = sig
  val bar : 'a -> 'a
  module M : sig
    val foo : 'a -> 'a
  end
end

module type S' = sig
  include S @@ portable
end

[%%expect{|
module type S =
  sig val bar : 'a -> 'a module M : sig val foo : 'a -> 'a end end
module type S' =
  sig
    val bar : 'a -> 'a @@ portable
    module M : sig val foo : 'a -> 'a @@ portable end
  end
|}]

(* Modules *)

module type S = sig end
module M = struct end
[%%expect{|
module type S = sig end
module M : sig end @@ stateless
|}]

module F (X : S @ portable) = struct
end
[%%expect{|
module F : functor (X : S @ portable) -> sig end @@ stateless
|}]

module F (_ : S @ portable) = struct
end
[%%expect{|
module F : S @ portable -> sig end @@ stateless
|}]

module M' = (M : S @ portable)
[%%expect{|
module M' : S @@ stateless
|}]

module F (M : S @ portable) : S @ portable = struct
end
[%%expect{|
module F : functor (M : S @ portable) -> S @@ stateless
|}]

module F (M : S @ portable) @ portable = struct
end
[%%expect{|
module F : functor (M : S @ portable) -> sig end @@ stateless
|}]



(* the similar syntax for expressions are not allowed because @ might
  be an binary operator *)
module M' = (M @ portable)
[%%expect{|
module M' = M @@ stateless
|}]

module M' = (M : S @ portable)
[%%expect{|
module M' : S @@ stateless
|}]

module M @ portable = struct end
[%%expect{|
module M : sig end @@ stateless
|}]

module M : S @ portable = struct end
[%%expect{|
module M : S @@ stateless
|}]

module type S' = functor () (M : S @ portable) (_ : S @ portable) -> S @ portable
[%%expect{|
module type S' =
  functor () (M : S @ portable) -> S @ portable -> S @ portable
|}]


module type S' = () -> S @ portable -> S @ portable -> S @ portable
[%%expect{|
module type S' = functor () -> S @ portable -> S @ portable -> S @ portable
|}]

(* Unlike arrow type, which is by default interpreted as curried and extra
   parens opt out, functor types are never treated as curried. *)
module type S' = S @ local -> S -> S
module type S'' = S @ local -> (S -> S)
[%%expect{|
module type S' = S @ local -> S -> S
module type S'' = S @ local -> S -> S
|}]

module (F @ portable) () = struct end
[%%expect{|
module F : functor () -> sig end @@ stateless
|}]

module (G @ portable) () = F

[%%expect{|
module G : functor () -> (functor () -> sig end) @ contended @@ portable
|}]

module (G @ portable) (F : (S @ unique -> S @ once) @ local) @ contended = struct end
[%%expect{|
module G :
  functor (F : (S @ unique -> S @ once) @ local) -> sig end @ contended @@
  stateless
|}]

module (G' @ portable) = F
[%%expect{|
module G' = F @@ stateless
|}]

module rec (F @ portable) () = struct end
and (G @ portable) () = struct end
[%%expect{|
File "_none_", line 1:
Error: Recursive modules require an explicit module type.
|}]

module type T = sig
  module M : S @@ portable
  module M = N @@ portable
  module (M @@ portable) = N
  module M0 (_ : S @ portable) (X : S @ portable) : S @ portable
  (* The above last [@ portable] is the return mode of the functor, not the
  modality on the module declaration; To do that, one must write in the
  following ways. *)
  module (M0 @@ portable) (_ : S @ portable) (X : S @ portable) : S @ portable
  module M0 : functor (_ : S @ portable) (X : S @ portable) -> S @ portable @@ portable

  module M0 : S @ portable -> S @ portable -> S @ portable @@ portable

  module rec F : sig end @@ portable
  and G : sig end @@ portable
end
[%%expect{|
Line 3, characters 13-14:
3 |   module M = N @@ portable
                 ^
Error: Unbound module "N"
|}]

let foo () =
  let module (F @ portable) () = struct end in
  ()
[%%expect{|
val foo : unit -> unit = <fun>
|}]

(**********)
(* stack *)

let f x = stack_ (ref x)

[%%expect{|
Line 1, characters 10-24:
1 | let f x = stack_ (ref x)
              ^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]

type t = { a : int }
let f a =
  let y = stack_ { a } in
  y.a

[%%expect{|
type t = { a : int; }
val f : int -> int = <fun>
|}]

let apply ~(f @ local) x = f x [@nontail]
let double1 y = apply ~f:(stack_ fun x -> x + y) y [@nontail]
let double2 y = apply ~f:(stack_ function x -> x + y) y [@nontail]

[%%expect{|
val apply : f:('a -> 'b) @ local -> 'a -> 'b = <fun>
val double1 : int -> int = <fun>
val double2 : int -> int = <fun>
|}]

let make_tuple x y z = stack_ (x, y), z
[%%expect{|
Line 1, characters 23-36:
1 | let make_tuple x y z = stack_ (x, y), z
                           ^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "global"
         because it is an element of the tuple at line 1, characters 23-39
         which is expected to be "global" because it is an allocation
         which is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]

type u = A of unit | C of int | B of int * int | D

let create_us () =
  let a = stack_ A () in
  let b = stack_ B (1, 2) in
  let c = stack_ C 3 in
  let d = stack_ D in
  let e = stack_ a#b in
  ()

[%%expect{|
type u = A of unit | C of int | B of int * int | D
Line 7, characters 17-18:
7 |   let d = stack_ D in
                     ^
Error: This expression is not an allocation site.
|}]

let unary_minus_plus () =
  let x = 42 in
  let a = stack_ (-x) in
  let b = stack_ (-42) in
  let c = stack_ (-(-42)) in
  let d = stack_ (+x) in
  let e = stack_ (+42) in
  ()
[%%expect{|
Line 4, characters 17-22:
4 |   let b = stack_ (-42) in
                     ^^^^^
Error: Stack allocating literals is not supported;
       they are not allocated at runtime.
|}]

(**********)
(* unique *)

(* No syntax; the unique extension just enables the uniqueness checker. *)


(*******************)
(* Include functor *)

module F_struct (_ : sig end) = struct
end

module type F_sig = functor (_ : sig end) -> sig end

module T = struct
  include functor F_struct
end;;

module type S = sig
  include functor F_sig
end;;

[%%expect{|
module F_struct : sig end -> sig end @@ stateless
module type F_sig = sig end -> sig end
module T : sig end @@ stateless
module type S = sig end
|}]

(********************)
(* Immutable arrays *)

let f x =
  match x with
  | [::] -> [::]
  | ([:x:] [@test.attr1]) -> (([:x:])[@test.attr1])
  | ([:x;y:] [@test.attr2][@test.attr3]) ->
      ([:x;y:] [@test.attr2][@test.attr3])
  | _ -> assert false;;

[%%expect{|
val f : ('a : value_maybe_null). 'a iarray -> 'a iarray = <fun>
|}]

(******************)
(* Labeled tuples *)
let z, punned = 4, 5
let x_must_be_even _ = assert false
exception Odd
type 'a t = T of 'a

let x = (~x:1, ~y:2)
let x = ((~x:1, ~y:2) [@test.attr])
let _ = ( ~x: 5, 2, ~z, ~(punned:int))
let (x : (x:int * y:int)) = (~x:1, ~y:2)
let (x : ((x:int * y:int) [@test.attr])) = (~x:1, ~y:2)
let ~x:(T x), T y = ~x:(T 5), T 10

[%%expect{|
val z : int = 4
val punned : int = 5
val x_must_be_even : 'a -> 'b = <fun>
exception Odd
type 'a t = T of 'a
val x : x:int * y:int = (~x:1, ~y:2)
val x : x:int * y:int = (~x:1, ~y:2)
- : x:int * int * z:int * punned:int = (~x:5, 2, ~z:4, ~punned:5)
val x : x:int * y:int @@ stateless = (~x:1, ~y:2)
val x : x:int * y:int @@ stateless = (~x:1, ~y:2)
val x : int = 5
val y : int = 10
|}]

let (~x:x0, ~s, ~(y:int), ..) : (x:int * s:string * y:int * string) =
   (~x: 1, ~s: "a", ~y: 2, "ignore me")

[%%expect{|
val x0 : int @@ stateless = 1
val s : string @@ stateless = "a"
val y : int @@ stateless = 2
|}]

module M : sig
  val f : (x:int * string) -> (x:int * string)
  val mk : unit -> (x:bool * y:string)
end = struct
  let f x = x
  let mk () = (~x:false, ~y:"hi")
end

module X_int_int = struct
   type t = (x:int * int)
end

[%%expect{|
module M :
  sig
    val f : (x:int * string) -> x:int * string
    val mk : unit -> x:bool * y:string
  end @@ stateless
module X_int_int : sig type t = x:int * int end @@ stateless
|}]

let foo xy k_good k_bad =
   match x_must_be_even xy with
   | (~x, y) -> k_good ()
   | exception Odd -> k_bad ()

let (~(x:int), ~y, _) = (~x: 1, ~y: 2, "ignore me")
let ((~(x:int), ~y, _) [@test.attr]) = (~x: 1, ~y: 2, "ignore me")
let f = fun (~foo, ~bar:bar) -> foo * 10 + bar
let f ((~(x:int),y) : (x:int * int)) : int = x + y

[%%expect{|
val foo : 'a -> (unit -> 'b) -> (unit -> 'b) -> 'b = <fun>
val x : int @@ stateless = 1
val y : int = 2
val x : int @@ stateless = 1
val y : int = 2
val f : (foo:int * bar:int) -> int = <fun>
val f : (x:int * int) -> int = <fun>
|}]

type xy = (x:int * y:int)

(* Reordering and partial matches *)
let lt = (~x:1, ~y:2, ~x2:3, 4)

let matches =
  let (~x, .. ) = lt in
  x

let matches =
  let (~y, ~x, .. ) = lt in
  (x, y)

[%%expect{|
type xy = x:int * y:int
val lt : x:int * y:int * x2:int * int = (~x:1, ~y:2, ~x2:3, 4)
val matches : int = 1
val matches : int * int = (1, 2)
|}]

(********************)
(* Unboxed literals *)

module Float_u = Stdlib_upstream_compatible.Float_u
module Int8_u = Stdlib_stable.Int8_u
module Int16_u = Stdlib_stable.Int16_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Int_u = Stdlib_stable.Int_u
module Char_u = Stdlib_stable.Char_u

[%%expect{|
module Float_u = Stdlib_upstream_compatible.Float_u
module Int8_u = Stdlib_stable.Int8_u
module Int16_u = Stdlib_stable.Int16_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Int_u = Stdlib_stable.Int_u
module Char_u = Stdlib_stable.Char_u
|}]

let test_float s f =
  Format.printf "%s: %f\n" s (Float_u.to_float f); Format.print_flush ()
let test_int8 s f =
  Format.printf "%s: %d\n" s (Int8_u.to_int f); Format.print_flush ()
let test_int16 s f =
  Format.printf "%s: %d\n" s (Int16_u.to_int f); Format.print_flush ()
let test_int32 s f =
  Format.printf "%s: %ld\n" s (Int32_u.to_int32 f); Format.print_flush ()
let test_int64 s f =
  Format.printf "%s: %Ld\n" s (Int64_u.to_int64 f); Format.print_flush ()
let test_int s f =
  Format.printf "%s: %d\n" s (Int_u.to_int f); Format.print_flush ()
let test_nativeint s f =
  Format.printf "%s: %s\n" s (Nativeint_u.to_string f); Format.print_flush ()
let test_char s f =
  Format.printf "%s: %C\n" s (Char_u.to_char f); Format.print_flush ()

[%%expect{|
val test_float : string -> Float_u.t -> unit = <fun>
val test_int8 : string -> int8# -> unit = <fun>
val test_int16 : string -> int16# -> unit = <fun>
val test_int32 : string -> Int32_u.t -> unit = <fun>
val test_int64 : string -> Int64_u.t -> unit = <fun>
val test_int : string -> int# -> unit = <fun>
val test_nativeint : string -> Nativeint_u.t -> unit = <fun>
val test_char : string -> char# -> unit = <fun>
|}]

(* Expressions *)

let x = test_float "e" #2.718281828459045
let x = test_float "negative_one_half" (-#0.5)
let x = test_float "negative_one_half" (- #0.5)
let x = test_float "negative_one_half" (-.#0.5)
let x = test_float "negative_one_half" (-. #0.5)
let x = test_float "positive_one_dot" (+#1.)
let x = test_float "positive_one_dot" (+ #1.)
let x = test_float "positive_one_dot" (+.#1.)
let x = test_float "positive_one_dot" (+. #1.)
let x = test_float "one_billion" (#1e9)
let x = test_float "one_twenty_seven_point_two_five_in_floating_hex" (#0x7f.4)
let x = test_float "five_point_three_seven_five_in_floating_hexponent" (#0xa.cp-1)

let x = test_nativeint "zero" (#0n)
let x = test_int "zero" (#0m)
let x = test_int8 "positive_one" (+#1s)
let x = test_int8 "positive_one" (+ #1s)
let x = test_int16 "positive_one" (+#1S)
let x = test_int16 "positive_one" (+ #1S)
let x = test_int32 "positive_one" (+#1l)
let x = test_int32 "positive_one" (+ #1l)
let x = test_int64 "negative_one" (-#1L)
let x = test_int64 "negative_one" (- #1L)
let x = test_nativeint "two_fifty_five_in_hex" (#0xFFn)
let x = test_int "ten_in_binary" (#0b1010m)
let x = test_int8 "one_hundred_in_octal" (#0o144s)
let x = test_int16 "two_hundred_in_hex" (#0xC8S)
let x = test_int32 "twenty_five_in_octal" (#0o31l)
let x = test_int64 "forty_two_in_binary" (#0b101010L)
let x = test_char "untagged char" (#'c')

[%%expect{|
e: 2.718282
val x : unit = ()
negative_one_half: -0.500000
val x : unit = ()
negative_one_half: -0.500000
val x : unit = ()
negative_one_half: -0.500000
val x : unit = ()
negative_one_half: -0.500000
val x : unit = ()
positive_one_dot: 1.000000
val x : unit = ()
positive_one_dot: 1.000000
val x : unit = ()
positive_one_dot: 1.000000
val x : unit = ()
positive_one_dot: 1.000000
val x : unit = ()
one_billion: 1000000000.000000
val x : unit = ()
one_twenty_seven_point_two_five_in_floating_hex: 127.250000
val x : unit = ()
five_point_three_seven_five_in_floating_hexponent: 5.375000
val x : unit = ()
zero: 0
val x : unit = ()
zero: 0
val x : unit = ()
positive_one: 1
val x : unit = ()
positive_one: 1
val x : unit = ()
positive_one: 1
val x : unit = ()
positive_one: 1
val x : unit = ()
positive_one: 1
val x : unit = ()
positive_one: 1
val x : unit = ()
negative_one: -1
val x : unit = ()
negative_one: -1
val x : unit = ()
two_fifty_five_in_hex: 255
val x : unit = ()
ten_in_binary: 10
val x : unit = ()
one_hundred_in_octal: 100
val x : unit = ()
two_hundred_in_hex: 200
val x : unit = ()
twenty_five_in_octal: 25
val x : unit = ()
forty_two_in_binary: 42
val x : unit = ()
untagged char: 'c'
val x : unit = ()
|}]

(* Patterns *)

let f x =
  match x with
  | #4. -> `Four
  | #5. -> `Five
  | _ -> `Other
;;

let x =
  match f #5. with
  | `Five -> ()
  | _ -> assert false;;

let f x =
  match x with
  | #4. -> #0.
  | #5. -> #1.
  | x ->  x
;;

[%%expect{|
val f : float# -> [> `Five | `Four | `Other ] = <fun>
val x : unit = ()
val f : float# -> float# = <fun>
|}]
;;
test_float "result" (f #7.);;

let f x =
  match x with
  | #4. -> #0.
  | #5. -> #1.
  | #6. -> #2.
  | #7. -> #3.
  | #8. -> #4.
  | #9. -> #5.
  | #10. -> #6.
  | #11. -> #7.
  | x ->  x
;;

test_float "larger match result" (f #7.);;


let f x =
  match x with
  | #4L -> `Four
  | #5L -> `Five
  | _ -> `Other
;;

[%%expect{|
result: 7.000000
- : unit = ()
val f : float# -> float# = <fun>
larger match result: 3.000000
- : unit = ()
val f : int64_u -> [> `Five | `Four | `Other ] = <fun>
|}]

let x =
  match f #4L with
  | `Four -> ()
  | _ -> assert false;;

let f x =
  match x with
  | #4L -> #0L
  | #5L -> #1L
  | x ->  x
;;

test_int64 "result" (f #7L);;

[%%expect{|
val x : unit = ()
val f : int64_u -> int64_u = <fun>
result: 7
- : unit = ()
|}]

(* Ranges of `char#` are allowed. *)
let x =
  match #'c' with
  | #'a'..#'z' -> 10
  | _ -> 20
;;

[%%expect{|
val x : int = 10
|}]

(*******************)
(* Unboxed records *)

type 'a boxed_with_idx = { data : 'a ; i : int }
type 'a with_idx : value & immediate =
  'a boxed_with_idx# = #{ data : 'a ; i : int }
let idx #{ data = _ ; i } = i
let #{ data = payload; _ } = #{ data = "payload" ; i = 0 }
let inc r = #{ r with i = r.#i + 1 }
type inherited : float64 = #{ inherit f : float# }
[%%expect{|
type 'a boxed_with_idx = { data : 'a; i : int; }
type 'a with_idx = 'a boxed_with_idx# = #{ data : 'a; i : int; }
val idx : 'a with_idx -> int = <fun>
val payload : string = "payload"
val inc : 'a with_idx -> 'a with_idx = <fun>
type inherited = #{ inherit f : float#; }
|}]

(*****************)
(* Block indices *)

type 'a r = { foo : 'a }
let idx_r () = (.foo)
let idx_r_r () = (.foo.#foo)
[%%expect{|
type 'a r = { foo : 'a; }
val idx_r : unit -> ('a r, 'a) idx_imm = <fun>
val idx_r_r : unit -> ('a r# r, 'a) idx_imm = <fun>
|}]

(* Block index as block access (index deepening) *)
type 'a s = { a : 'a; mutable b: 'a; mutable c: 'a [@atomic] }

let idx_a = (.a)
let idx_b = (.b)
let idx_c = (.c)
[%%expect{|
type 'a s = { a : 'a; mutable b : 'a; mutable c : 'a [@atomic]; }
val idx_a : ('a s, 'a) idx_imm = <abstr>
val idx_b : ('a s, 'a) idx_mut = <abstr>
val idx_c : ('a s, 'a) idx_atomic = <abstr>
|}]

let idx_a' = (.idx_imm(idx_a).#foo)
let idx_b' = (.idx_mut(idx_b).#foo)
let idx_c' = (.idx_atomic(idx_c).#foo)
[%%expect{|
val idx_a' : ('a r# s, 'a) idx_imm = <abstr>
val idx_b' : ('a r# s, 'a) idx_mut = <abstr>
val idx_c' : ('a r# s, 'a) idx_atomic = <abstr>
|}]

module Borrow = struct
  let f () =
    let x = "hello" in
    let y = borrow_ x in
    ()

  let g x y =
    String.concat (borrow_ x) (borrow_ y)

  let h x =
    match borrow_ x with
    | true -> ()
    | false -> ()
end
[%%expect{|
Line 8, characters 18-29:
8 |     String.concat (borrow_ x) (borrow_ y)
                      ^^^^^^^^^^^
Error: This value is "local" because it is borrowed.
       However, the highlighted expression is expected to be "global".
|}]

(*************************************)
(* Modal kinds and kind declarations *)

(* supported *)
type 'a list : immutable_data with 'a
type ('a, 'b) either : immutable_data with 'a * 'b
type 'a contended : immutable_data with 'a @@ contended
type 'a contended_with_int : immutable_data with 'a @@ contended with int

[%%expect{|
type 'a list : immutable_data with 'a
type ('a, 'b) either : immutable_data with 'a with 'b
type 'a contended : immutable_data with 'a @@ contended
type 'a contended_with_int : immutable_data with 'a @@ contended
|}]

type 'a abstract
type existential_abstract : immutable_data with (type : value mod portable) abstract =
  | Mk : ('a : value mod portable) abstract -> existential_abstract
[%%expect{|
type 'a abstract
type existential_abstract =
    Mk : ('a : value mod portable). 'a abstract -> existential_abstract
|}]

module M : sig
  kind_ immediate = value mod global many
  kind_ immutable_data = value mod many
  kind_ immutable = value
  kind_ data = value mod many
  kind_ abstract
end = struct
  kind_ immediate = value mod global many
  kind_ immutable_data = value mod many
  kind_ immutable = value
  kind_ data = value mod many
  kind_ abstract
end
[%%expect{|
module M :
  sig
    kind_ immediate = value mod global many
    kind_ immutable_data = value mod many
    kind_ immutable = value
    kind_ data = value mod many
    kind_ abstract
  end @@ stateless
|}]

module type S = sig kind_ k end
module type S1 = S with kind_ k = value mod portable
module type S2 = S with kind_ k := value mod global
[%%expect{|
module type S = sig kind_ k end
module type S1 = sig kind_ k = value mod portable end
module type S2 = sig end
|}]

(* not yet supported *)
module _ : sig
  type 'a gel : kind_of_ 'a mod global
  type 'a t : _
end = struct
  type 'a gel : kind_of_ 'a mod global
  type 'a t : _
end

(* CR layouts: Expect this output to change once `kind_of_` is   supported.
   Internal ticket 2912. *)
[%%expect{|
Line 5, characters 16-27:
5 |   type 'a gel : kind_of_ 'a mod global
                    ^^^^^^^^^^^
Error: Unimplemented kind syntax
|}]

(**************************)
(* Polymorphic parameters *)

type t = ('a. 'a -> 'a) -> int

let f (_ : 'a. 'a -> 'a) = ()

[%%expect{|
type t = ('a. 'a -> 'a) -> int
val f : ('a. 'a -> 'a) -> unit = <fun>
|}]

(************************)
(* Module strengthening *)

module type S = sig
  type t1
  type t2
  type t3
end

module M = struct
  type t1 = int
  type t2 = K of string
  type t3
end

module type S2 = S with M

[%%expect{|
module type S = sig type t1 type t2 type t3 end
module M : sig type t1 = int type t2 = K of string type t3 end @@ stateless
module type S2 = sig type t1 = M.t1 type t2 = M.t2 type t3 = M.t3 end
|}]

(*****************)
(* small numbers *)

type t1 = float32
type t2 = float32_u
type t3 = int8
type t4 = int8#
type t5 = int16
type t6 = int16#

let x = 3.14s
let x () = #3.14s
let y = 42s
let y () = #42s
let z = 42S
let z () = #42S

[%%expect{|
type t1 = float32
type t2 = float32_u
type t3 = int8
type t4 = int8#
type t5 = int16
type t6 = int16#
val x : float32 = 3.1400001s
val x : unit -> float32_u = <fun>
val y : int8 = 42s
val y : unit -> int8# = <fun>
val z : int16 = 42S
val z : unit -> int16# = <fun>
|}]

(********)
(* simd *)
(* CR mslater: Move documentation to GitHub *)

type t1 = int8x16
type t2 = int16x8
type t3 = int32x4
type t4 = int64x2
type t5 = float32x4
type t6 = float64x2

[%%expect{|
type t1 = int8x16
type t2 = int16x8
type t3 = int32x4
type t4 = int64x2
type t5 = float32x4
type t6 = float64x2
|}]

(**************)
(* zero_alloc *)

(* CR gyorsh or ccasinghino: Add examples *)
(* CR gyorsh or ccasinghino: Add documentation to GitHub *)

(*****************)
(* error_message *)

let f (x : bool) = (x : int)[@error_message "custom message"]

[%%expect{|
Line 1, characters 20-21:
1 | let f (x : bool) = (x : int)[@error_message "custom message"]
                        ^
Error: The value "x" has type "bool" but an expression was expected of type
         "int"
       custom message
|}]

let f (v : float#) : ((_ : value)[@error_message "need a value"]) = v

[%%expect{|
Line 1, characters 68-69:
1 | let f (v : float#) : ((_ : value)[@error_message "need a value"]) = v
                                                                        ^
Error: The value "v" has type "float#" but an expression was expected of type
         "('a : value)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the annotation on the wildcard _ at line 1, characters 22-33.
         need a value
|}]

(*********************************)
(* Instance names as identifiers *)

module Base (_ : sig end) (_ : sig end) (_ : sig end) (_ : sig end) = struct end
module Name1 = struct end
module Name2 = struct end
module Value1 = struct end
module Value2 (_ : sig end) (_ : sig end) = struct end
module Name2_1 = struct end
module Name2_1 = struct end

module _ = Base(Name1)(Value1)(Name2)(Value2(Name2_1)(Value2_1)) [@jane.non_erasable.instances]


[%%expect{|
module Base : sig end -> sig end -> sig end -> sig end -> sig end @@
  stateless
module Name1 : sig end @@ stateless
module Name2 : sig end @@ stateless
module Value1 : sig end @@ stateless
module Value2 : sig end -> sig end -> sig end @@ stateless
module Name2_1 : sig end @@ stateless
module Name2_1 : sig end @@ stateless
Line 9, characters 11-95:
9 | module _ = Base(Name1)(Value1)(Name2)(Value2(Name2_1)(Value2_1)) [@jane.non_erasable.instances]
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Unbound module "Base[Name1:Value1][Name2:Value2[Name2_1:Value2_1]]"
|}]

(***************)
(* Overwriting *)


let overwrite_tuple = function
    (a, b) as t -> overwrite_ t with (b, _)

type record = { a : int; b : int }

let overwrite_record = function
    { a; b } as t -> overwrite_ t with { b = a; a = _ }

let overwrite_record = function
    { a; b } as t -> overwrite_ t with { b = a }

let ret_record () = { a = 1; b = 2 }

let overwrite_record () =
  overwrite_ (ret_record ()) with { b = a }

type constructor = C of { a : int; b : int }

let overwrite_constructor = function
    C { a; b } as t -> overwrite_ t with C { b = a; a = _ }

let overwrite_constructor = function
    C { a; b } as t -> overwrite_ t with C { b = a }
[%%expect{|
Line 2, characters 19-43:
2 |     (a, b) as t -> overwrite_ t with (b, _)
                       ^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(************)
(* call_pos *)

let f ~(x : [%call_pos]) () = x;;

[%%expect{|
val f : x:[%call_pos] -> unit -> lexing_position = <fun>
|}]

type t = x:[%call_pos] -> int

[%%expect{|
type t = x:[%call_pos] -> int
|}]

let f g here = g ~(here : [%call_pos])

[%%expect{|
val f : (here:[%call_pos] -> 'a) -> lexing_position -> 'a = <fun>
|}]

(***************)
(* let mutable *)

let triangle_10 = let mutable x = 0 in
  for i = 1 to 10 do
    x <- x + i
  done;
  (x : int)
;;

[%%expect{|
val triangle_10 : int = 55
|}]

(*****************************)
(* attributes on type params *)

type 'a[@foo]  t
[%%expect{|
type 'a t
|}]

type ('a[@foo] : any) t
[%%expect{|
type ('a : any) t
|}]

type _[@foo]  t
[%%expect{|
type _ t
|}]

type (_[@foo] : any) t
[%%expect{|
type (_ : any) t
|}]

type ('a, 'b[@foo])  t
[%%expect{|
type ('a, 'b) t
|}]

type ('a, 'b[@foo] : any)  t
[%%expect{|
type ('a, 'b : any) t
|}]

type ('a, _[@foo])  t
[%%expect{|
type ('a, _) t
|}]

type ('a, _[@foo] : any)  t
[%%expect{|
type ('a, _ : any) t
|}]

(**********************************************)
(* attributes on module aliases in signatures *)
module Foo = struct end
module type S = sig
  module Foo = Foo [@foo] @@ nonportable
end
[%%expect{|
module Foo : sig end @@ stateless
module type S = sig module Foo = Foo end
|}]

(* make sure loc is set correctly *)
module type S = sig
  module Bar = Bar [@foo] @@ nonportable
end
[%%expect{|
Line 2, characters 15-18:
2 |   module Bar = Bar [@foo] @@ nonportable
                   ^^^
Error: Unbound module "Bar"
|}]

(*********************)
(* quotations syntax *)

(* Test will only be added once quotations work end-to-end. *)

(*************************)
(* unboxed unit literals *)

let f #() = #()

[%%expect{|
val f : unit# -> unit# = <fun>
|}]

(*************************)
(* unboxed bool literals *)

let f = function #false -> #true | #true -> #false

[%%expect{|
val f : bool# -> bool# = <fun>
|}]

(***********************)
(* layout polymorphism *)

let f (_ : (repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) = ()
[%%expect{|
val f : ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit = <fun>
|}]

(*****************)
(* let poly_ and val poly_ *)

let poly_ id : 'a. 'a -> 'a = fun x -> x
[%%expect{|
Line 1, characters 10-12:
1 | let poly_ id : 'a. 'a -> 'a = fun x -> x
              ^^
Error: This binding has no layout variables, so "poly_" has no effect.
       Consider using a regular "let" instead.
|}]

let poly_ id = fun x -> x
[%%expect{|
val poly_ id : 'a -> 'a = <lpoly>
|}]

let poly_ const : 'a 'b. 'a -> 'b -> 'a = fun x _ -> x
[%%expect{|
Line 1, characters 10-15:
1 | let poly_ const : 'a 'b. 'a -> 'b -> 'a = fun x _ -> x
              ^^^^^
Error: This binding has no layout variables, so "poly_" has no effect.
       Consider using a regular "let" instead.
|}]

module type S_poly = sig
  val poly_ f : 'a. 'a -> 'a
  val poly_ g : 'a 'b. 'a -> 'b -> 'c -> 'a
  val poly_ h : 'a -> 'b -> 'a
end
[%%expect{|
Line 2, characters 16-28:
2 |   val poly_ f : 'a. 'a -> 'a
                    ^^^^^^^^^^^^
Warning 219: This value description has no layout-polymorphic type variables,
  so "poly_" has no effect. Consider using a regular "val" instead.

module type S_poly =
  sig
    val f : 'a -> 'a
    val poly_ g : 'a 'b. 'a -> 'b -> 'c -> 'a
    val poly_ h : 'a -> 'b -> 'a
  end
|}]

let poly_ f : 'a. 'a -> 'a = fun x -> x
and poly_ g : 'a 'b. 'a -> 'b -> 'a = fun x _ -> x
[%%expect{|
Line 2, characters 10-11:
2 | and poly_ g : 'a 'b. 'a -> 'b -> 'a = fun x _ -> x
              ^
Error: This binding has no layout variables, so "poly_" has no effect.
       Consider using a regular "let" instead.
|}]

(* Mixed poly and non-poly in mutually recursive bindings *)
let poly_ f : 'a. 'a -> 'a = fun x -> x
and g = fun x -> x
[%%expect{|
Line 2, characters 0-18:
2 | and g = fun x -> x
    ^^^^^^^^^^^^^^^^^^
Error: All bindings in a "let" must be either all "poly_" or all non-"poly_"
|}]

let h = fun x -> x
and poly_ k : 'a. 'a -> 'a = fun x -> x
[%%expect{|
Line 2, characters 0-39:
2 | and poly_ k : 'a. 'a -> 'a = fun x -> x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: All bindings in a "let" must be either all "poly_" or all non-"poly_"
|}]

let m = fun x -> x
and poly_ n : 'a. 'a -> 'a = fun x -> x
and p = fun x -> x
[%%expect{|
Line 2, characters 0-39:
2 | and poly_ n : 'a. 'a -> 'a = fun x -> x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: All bindings in a "let" must be either all "poly_" or all non-"poly_"
|}]

module type S = sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b
end
[%%expect{|
module type S = sig val poly_ f : 'a -> 'b end
|}]

(*************************************************)
(* Attributes on constrained function parameters *)

let f ((x : int) [@test.attr]) = x
[%%expect{|
val f : int -> int = <fun>
|}]

let f ~l:((x : int) [@test.attr]) = x
[%%expect{|
val f : l:int -> int = <fun>
|}]

let f ?l:((x : int option) [@test.attr]) () = x
[%%expect{|
val f : ?l:int -> unit -> int option = <fun>
|}]

let f ?l:((x : int) [@test.attr] = 0) () = x
[%%expect{|
val f : ?l:int -> unit -> int = <fun>
|}]

let f ((x : int) [@test.attr] @ local) = x
[%%expect{|
val f : int @ local -> int = <fun>
|}]

let f ~l:((x : int) [@test.attr] @ local) = x
[%%expect{|
val f : l:int @ local -> int = <fun>
|}]

(********************************)
(* exclave_ sequence precedence *)

let no_parens () = exclave_ (); ()
[%%expect{|
val no_parens : unit -> unit @ local = <fun>
|}]
let right_parens () = exclave_ ((); ())
[%%expect{|
val right_parens : unit -> unit @ local = <fun>
|}]
let left_parens () = (exclave_ ()); ()
[%%expect{|
Line 1, characters 21-34:
1 | let left_parens () = (exclave_ ()); ()
                         ^^^^^^^^^^^^^
Error: Exclave expression should only be in tail position of the current region.
|}]

(********)
(* Laws *)

(* Laws are parsed but not type checked yet. *)

law_? length_nonneg (xs : 'a list) : List.length xs >= 0
[%%expect{|
Line 1, characters 0-56:
1 | law_? length_nonneg (xs : 'a list) : List.length xs >= 0
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

law_? sum_pos x (y : int) : x > 0 implies_ y > 0 implies_ x + y > 0
[%%expect{|
Line 1, characters 0-67:
1 | law_? sum_pos x (y : int) : x > 0 implies_ y > 0 implies_ x + y > 0
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

module type S = sig
  val f : int -> int
  law_? f_id (x : int) : x >= 0 implies_ f x = x [@@test.attr]
end
[%%expect{|
Line 3, characters 2-62:
3 |   law_? f_id (x : int) : x >= 0 implies_ f x = x [@@test.attr]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

law_? trivial : true
[%%expect{|
Line 1, characters 0-20:
1 | law_? trivial : true
    ^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

(* Laws in every structure and signature position. *)

module M = struct
  law_? in_module : true
  module N = struct law_? in_nested_module : true end
  module type T = sig law_? in_nested_module_type : true end
end
module F (X : sig law_? in_functor_parameter : true end) = struct
  law_? in_functor_body : true
end
module type FT = functor (X : sig end) -> sig
  law_? in_functor_result : true
end
module G (X : sig end) : sig law_? in_result_constraint : true end = struct
  law_? in_result_constraint : true
end
module type FC = sig law_? in_first_class_module : true end
let first_class = (module M : FC)
include (struct law_? in_included_structure : true end)
[%%expect{|
Line 2, characters 2-24:
2 |   law_? in_module : true
      ^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

(* Parameters with and without type annotations. *)

law_? mixed x (y : int) z (t : 'a list) : x + y = z && t = []
law_? one_param (x : int) : x = x
law_? unannotated x y z : x + y + z = z + y + x
law_? polymorphic (xs : 'a list) (f : 'a -> 'b) :
  List.length (List.map f xs) = List.length xs
law_? complex_types
  (p : int * string) (f : int -> int -> int) (o : int option)
  (r : < m : int >) (v : [ `A | `B of int ]) (t : (int, string) Hashtbl.t) :
  true
[%%expect{|
Line 1, characters 0-61:
1 | law_? mixed x (y : int) z (t : 'a list) : x + y = z && t = []
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

(* Any number of assumptions. *)

law_? one (x : int) : x > 0 implies_ x <> 0
law_? three (x : int) (y : int) (z : int) :
  x > 0 implies_ y > 0 implies_ z > 0 implies_ x * y * z > 0
[%%expect{|
Line 1, characters 0-43:
1 | law_? one (x : int) : x > 0 implies_ x <> 0
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

(* Attributes on laws and on parameter types. *)

law_? attributed : true [@@attr]
law_? several_attributes (x : int) : x = x [@@attr1] [@@attr2 payload]
law_? attributed_param_type (x : int [@attr]) : true
[%%expect{|
Line 1, characters 0-32:
1 | law_? attributed : true [@@attr]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

(* Clauses are [expr]s. The test below contains far reaching expressions ([let],
   [if], [match], [fun], [try] and sequences). The parentheses make their ranges
   visible in the input. The test ensures that the clauses parse back to the
   same. *)

law_? clauses (a : bool) (n : int) :
  (let b = a in b) implies_ (if a then n else 0) >= 0 implies_
  (match n with 0 -> true | _ -> a) implies_ (ignore n; a) implies_
  (fun b -> b) a implies_ (try a with _ -> false)
[%%expect{|
Lines 1-4, characters 0-49:
1 | law_? clauses (a : bool) (n : int) :
2 |   (let b = a in b) implies_ (if a then n else 0) >= 0 implies_
3 |   (match n with 0 -> true | _ -> a) implies_ (ignore n; a) implies_
4 |   (fun b -> b) a implies_ (try a with _ -> false)
Error: Laws are not supported yet.
|}]

(* The spaces around [?] are optional, except if the law has no arguments (see
   [law_?foo:] in [laws_syntax_errors.ml]). *)

law_ ? spaced : true
[%%expect{|
Line 1, characters 0-20:
1 | law_ ? spaced : true
    ^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

law_ ?space_before x : true
[%%expect{|
Line 1, characters 0-27:
1 | law_ ?space_before x : true
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

law_?no_space x : true
[%%expect{|
Line 1, characters 0-22:
1 | law_?no_space x : true
    ^^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not supported yet.
|}]

(* [law] is an ordinary identifier, even next to [?]. *)

let apply (f : int -> ?x:int -> unit -> int) law = f law?x:None ()
[%%expect{|
val apply : (int -> ?x:int -> unit -> int) -> int -> int = <fun>
|}]

(*********************)
(* Address patterns *)

type addr_variant = K of u addr | L of u addr_imm
[%%expect{|
type addr_variant = K of u addr | L of u addr_imm
|}]

let f = function
  | K addr_ (A foo) -> foo
  | K addr_ (B _ | C _ | D) -> ()
  | L _ -> ()
[%%expect{|
val f : addr_variant -> unit = <fun>
|}]

let f (addr_ x) = x
[%%expect{|
val f : 'a addr -> 'a = <fun>
|}]

let f (addr_ (addr_ x)) = x
[%%expect{|
val f : 'a addr addr -> 'a = <fun>
|}]

let f (addr_ x : int addr) = x
[%%expect{|
val f : int addr -> int = <fun>
|}]

let f (addr_ x : string addr @ local) = x
[%%expect{|
val f : string addr @ local -> string @ local = <fun>
|}]

let f a = let addr_ x = a in x
[%%expect{|
val f : 'a addr -> 'a = <fun>
|}]

let f = function
  | L addr_imm_ (A foo) -> foo
  | L addr_imm_ (B _ | C _ | D) -> ()
  | K _ -> ()
[%%expect{|
val f : addr_variant -> unit = <fun>
|}]

let f (addr_imm_ x) = x
[%%expect{|
val f : 'a addr_imm -> 'a = <fun>
|}]

let f (addr_imm_ (addr_imm_ x)) = x
[%%expect{|
val f : 'a addr_imm addr_imm -> 'a = <fun>
|}]

let f (addr_imm_ x : int addr_imm) = x
[%%expect{|
val f : int addr_imm -> int = <fun>
|}]

let f (addr_imm_ x : string addr_imm @ local) = x
[%%expect{|
val f : string addr_imm @ local -> string @ local = <fun>
|}]

let f a = let addr_imm_ x = a in x
[%%expect{|
val f : 'a addr_imm -> 'a = <fun>
|}]

(************************)
(* Dereference patterns *)

let f (deref_ a, deref_ b) = #(a, b)
[%%expect{|
val f : 'a * 'b -> #('a addr_imm * 'b addr_imm) = <fun>
|}]

let f ({ contents = (x as deref_ a) as y }) = #(x, a, y)
[%%expect{|
val f : 'a ref -> #('a * 'a addr * 'a) = <fun>
|}]

(**********)
(* assume_safe_ *)

let f x = assume_safe_ x
[%%expect{|
val f : 'a -> 'a = <fun>
|}]

let apply f x = assume_safe_ f x
[%%expect{|
val apply : ('a -> 'b) -> 'a -> 'b = <fun>
|}]

let lambda f = assume_safe_ fun x -> f x
[%%expect{|
val lambda : ('a -> 'b) -> 'a -> 'b = <fun>
|}]

let nested x = assume_safe_ assume_safe_ assume_safe_ x
[%%expect{|
val nested : 'a -> 'a = <fun>
|}]

let quoted = <[ assume_safe_ 42 ]>
[%%expect{|
val quoted : <[int]> expr = <[assume_safe_ 42]>
|}]

let labeled x = let f ~x = x in f ~x:(assume_safe_ x)
[%%expect{|
val labeled : 'a -> 'a = <fun>
|}]

let ctor_field x = Some (assume_safe_ x)
[%%expect{|
val ctor_field : 'a -> 'a option = <fun>
|}]

type ('a, 'b) pair = Pair of 'a * 'b
let ctor_fields x y = Pair (assume_safe_ (x, y))
[%%expect{|
type ('a, 'b) pair = Pair of 'a * 'b
Line 2, characters 22-48:
2 | let ctor_fields x y = Pair (assume_safe_ (x, y))
                          ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The constructor "Pair" expects 2 argument(s),
       but is applied here to 1 argument(s)
|}]

let cons head tail = head :: assume_safe_ tail
[%%expect{|
val cons : 'a -> 'a list/2 -> 'a list/2 = <fun>
|}]

(**********)
(* proven_safe_ *)

let f x = proven_safe_ x
[%%expect{|
val f : 'a -> 'a = <fun>
|}]

let apply f x = proven_safe_ f x
[%%expect{|
val apply : ('a -> 'b) -> 'a -> 'b = <fun>
|}]

let lambda f = proven_safe_ fun x -> f x
[%%expect{|
val lambda : ('a -> 'b) -> 'a -> 'b = <fun>
|}]

let nested x = proven_safe_ proven_safe_ proven_safe_ x
[%%expect{|
val nested : 'a -> 'a = <fun>
|}]

let quoted = <[ proven_safe_ 42 ]>
[%%expect{|
val quoted : <[int]> expr = <[proven_safe_ 42]>
|}]

let labeled x = let f ~x = x in f ~x:(proven_safe_ x)
[%%expect{|
val labeled : 'a -> 'a = <fun>
|}]

let ctor_field x = Some (proven_safe_ x)
[%%expect{|
val ctor_field : 'a -> 'a option = <fun>
|}]

type ('a, 'b) pair = Pair of 'a * 'b
let ctor_fields x y = Pair (proven_safe_ (x, y))
[%%expect{|
type ('a, 'b) pair = Pair of 'a * 'b
Line 2, characters 22-48:
2 | let ctor_fields x y = Pair (proven_safe_ (x, y))
                          ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The constructor "Pair" expects 2 argument(s),
       but is applied here to 1 argument(s)
|}]

let cons head tail = head :: proven_safe_ tail
[%%expect{|
val cons : 'a -> 'a list/2 -> 'a list/2 = <fun>
|}]
