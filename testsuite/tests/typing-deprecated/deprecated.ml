(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

[@@@ocaml.warning "+3"];;

module X: sig
  type t [@@ocaml.deprecated]
  type s [@@ocaml.deprecated]
  type u [@@ocaml.deprecated]
  val x: t [@@ocaml.deprecated]
end = struct
  type t = int
  type s
  type u
  let x = 0
end;;
[%%expect.warn {|
Line 5, characters 9-10:
5 |   val x: t [@@ocaml.deprecated]
             ^
Alert deprecated: t
|}]

type t = X.t
;;
[%%expect.warn {|
Line 1, characters 9-12:
1 | type t = X.t
             ^^^
Alert deprecated: X.t
|}]

let x = X.x
;;
[%%expect.warn {|
Line 1, characters 8-11:
1 | let x = X.x
            ^^^
Alert deprecated: X.x
|}]

(* Patterns *)

let (_, foo [@deprecated], _) = 1, (), 3
;;
foo;;
[%%expect.warn {|
Line 1, characters 0-3:
1 | foo;;
    ^^^
Alert deprecated: foo
|}]

let (_, foo, bar) [@deprecated] = 1, (), 3
;;
foo;;

let f = function
  | bar, cho [@deprecated], _ -> cho + 1
;;
[%%expect.warn {|
Line 2, characters 33-36:
2 |   | bar, cho [@deprecated], _ -> cho + 1
                                     ^^^
Alert deprecated: cho
|}]

class c (_, (foo [@deprecated] : int)) =
  object
    val h = foo
  end
;;
[%%expect.warn {|
Line 3, characters 12-15:
3 |     val h = foo
                ^^^
Alert deprecated: foo
|}]

(* Type declarations *)

type t = X.t * X.s
;;
[%%expect.warn {|
Line 1, characters 9-12:
1 | type t = X.t * X.s
             ^^^
Alert deprecated: X.t

Line 1, characters 15-18:
1 | type t = X.t * X.s
                   ^^^
Alert deprecated: X.s
|}]

type t = X.t * X.s [@@ocaml.warning "-3"]
;;

type t1 = X.t [@@ocaml.warning "-3"]
and t2 = X.s
;;
[%%expect.warn {|
Line 2, characters 9-12:
2 | and t2 = X.s
             ^^^
Alert deprecated: X.s
|}]

type t = A of t [@@ocaml.deprecated]
;;
[%%expect.warn {|
Line 1, characters 14-15:
1 | type t = A of t [@@ocaml.deprecated]
                  ^
Alert deprecated: t
|}]

type t = A of t
  [@@ocaml.deprecated]
  [@@ocaml.warning "-3"]
;;

(* Type expressions *)

type t = (X.t * X.s) [@ocaml.warning "-3"]
;;

type t = (X.t [@ocaml.warning "-3"]) * X.s
;;
[%%expect.warn {|
Line 1, characters 39-42:
1 | type t = (X.t [@ocaml.warning "-3"]) * X.s
                                           ^^^
Alert deprecated: X.s
|}]


type t = A of (t [@ocaml.warning "-3"])
  [@@ocaml.deprecated]
;;

(* Pattern expressions *)

let _ = function (_ : X.t) -> ()
;;
[%%expect.warn {|
Line 1, characters 22-25:
1 | let _ = function (_ : X.t) -> ()
                          ^^^
Alert deprecated: X.t
|}]

let _ = function (_ : X.t)[@ocaml.warning "-3"] -> ()
;;


(* Module expressions and module declarations *)

module M = struct let x = X.x end
;;
[%%expect.warn {|
Line 1, characters 26-29:
1 | module M = struct let x = X.x end
                              ^^^
Alert deprecated: X.x
|}]

module M = (struct let x = X.x end)[@ocaml.warning "-3"]
;;

module M = struct let x = X.x end [@@ocaml.warning "-3"]
;;


module rec M : sig val x: X.t end = struct let x = X.x end
[%%expect.warn {|
Line 1, characters 26-29:
1 | module rec M : sig val x: X.t end = struct let x = X.x end
                              ^^^
Alert deprecated: X.t

Line 1, characters 51-54:
1 | module rec M : sig val x: X.t end = struct let x = X.x end
                                                       ^^^
Alert deprecated: X.x
|}]

module rec M : sig val x: X.t end =
  struct
    let x = X.x
  end [@@ocaml.warning "-3"]

module rec M :
  (sig val x: X.t end)[@ocaml.warning "-3"] =
  (struct let x = X.x end)[@ocaml.warning "-3"]

module rec M :
  (sig val x: X.t end)[@ocaml.warning "-3"] =
  struct let x = X.x end
[%%expect.warn {|
Line 3, characters 17-20:
3 |   struct let x = X.x end
                     ^^^
Alert deprecated: X.x
|}]

(* Module type expressions and module type declarations *)

module type S = sig type t = X.t end
;;
[%%expect.warn {|
Line 1, characters 29-32:
1 | module type S = sig type t = X.t end
                                 ^^^
Alert deprecated: X.t
|}]

module type S = (sig type t = X.t end)[@ocaml.warning "-3"]
;;

module type S = sig type t = X.t end[@@ocaml.warning "-3"]
;;


(* Class expressions, class declarations and class fields *)

class c = object method x = X.x end
;;
[%%expect.warn {|
Line 1, characters 28-31:
1 | class c = object method x = X.x end
                                ^^^
Alert deprecated: X.x
|}]

class c = object method x = X.x end[@@ocaml.warning "-3"]
;;

class c = (object method x = X.x end)[@ocaml.warning "-3"]
;;

class c = object method x = X.x [@@ocaml.warning "-3"] end
;;

(* Class type expressions, class type declarations
   and class type fields *)

class type c = object method x : X.t end
;;
[%%expect.warn {|
Line 1, characters 33-36:
1 | class type c = object method x : X.t end
                                     ^^^
Alert deprecated: X.t
|}]

class type c = object method x : X.t end[@@ocaml.warning "-3"]
;;

class type c = object method x : X.t end[@ocaml.warning "-3"]
;;

class type c = object method x : X.t [@@ocaml.warning "-3"] end
;;



(* External declarations *)

external foo: unit -> X.t = "foo"
;;
[%%expect.warn {|
Line 1, characters 22-25:
1 | external foo: unit -> X.t = "foo"
                          ^^^
Alert deprecated: X.t
|}]

external foo: unit -> X.t = "foo"[@@ocaml.warning "-3"]
;;


(* Eval *)
;;
X.x
;;
[%%expect.warn {|
Line 1, characters 0-3:
1 | X.x
    ^^^
Alert deprecated: X.x
|}]

;;
X.x [@@ocaml.warning "-3"]
;;

(* Open / include *)

module D = struct end[@@ocaml.deprecated]

open D
;;
[%%expect.warn {|
Line 1, characters 5-6:
1 | open D
         ^
Alert deprecated: module D
|}]

open D [@@ocaml.warning "-3"]
;;

include D
;;
[%%expect.warn {|
Line 1, characters 8-9:
1 | include D
            ^
Alert deprecated: module D
|}]

include D [@@ocaml.warning "-3"]
;;


(* Type extensions *)

type ext = ..
;;

type ext +=
  | A of X.t
  | B of (X.s [@ocaml.warning "-3"])
  | C of X.u [@ocaml.warning "-3"]
;;
[%%expect.warn {|
Line 2, characters 9-12:
2 |   | A of X.t
             ^^^
Alert deprecated: X.t
|}]

type ext +=
  | C of X.t
  [@@ocaml.warning "-3"]
;;


exception Foo of X.t
;;
[%%expect.warn {|
Line 1, characters 17-20:
1 | exception Foo of X.t
                     ^^^
Alert deprecated: X.t
|}]

exception Foo of X.t [@ocaml.warning "-3"]
;;


(* Labels/constructors/fields *)

type t =
  | A of X.t
  | B of X.s [@ocaml.warning "-3"]
  | C of (X.u [@ocaml.warning "-3"])
;;
[%%expect.warn {|
Line 2, characters 9-12:
2 |   | A of X.t
             ^^^
Alert deprecated: X.t
|}]

type t =
  {
    a: X.t;
    b: X.s [@ocaml.warning "-3"];
    c: (X.u [@ocaml.warning "-3"]);
  }
;;
[%%expect.warn {|
Line 3, characters 7-10:
3 |     a: X.t;
           ^^^
Alert deprecated: X.t
|}]


type t =
  <
    a: X.t;
    b: X.s [@ocaml.warning "-3"];
    c: (X.u [@ocaml.warning "-3"]);
  >
;;
[%%expect.warn {|
Line 3, characters 7-10:
3 |     a: X.t;
           ^^^
Alert deprecated: X.t
|}]


type t =
  [
  | `A of X.t
  | `B of X.s [@ocaml.warning "-3"]
  | `C of (X.u [@ocaml.warning "-3"])
  ]
;;
[%%expect.warn {|
Line 3, characters 10-13:
3 |   | `A of X.t
              ^^^
Alert deprecated: X.t
|}]


(* Test for ocaml.ppwarning, and its interactions with ocaml.warning *)


[@@@ocaml.ppwarning "Pp warning!"]
;;
[%%expect.warn {|
Line 1, characters 20-33:
1 | [@@@ocaml.ppwarning "Pp warning!"]
                        ^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning!
|}]


let x = () [@ocaml.ppwarning "Pp warning 1!"]
    [@@ocaml.ppwarning  "Pp warning 2!"]
;;
[%%expect.warn {|
Line 2, characters 24-39:
2 |     [@@ocaml.ppwarning  "Pp warning 2!"]
                            ^^^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning 2!

Line 1, characters 29-44:
1 | let x = () [@ocaml.ppwarning "Pp warning 1!"]
                                 ^^^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning 1!
|}]

type t = unit
    [@ocaml.ppwarning "Pp warning!"]
;;
[%%expect.warn {|
Line 2, characters 22-35:
2 |     [@ocaml.ppwarning "Pp warning!"]
                          ^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning!
|}]

module X = struct
  [@@@ocaml.warning "-22"]

  [@@@ocaml.ppwarning "Pp warning1!"]

  [@@@ocaml.warning "+22"]

  [@@@ocaml.ppwarning "Pp warning2!"]
end
;;
[%%expect.warn {|
Line 8, characters 22-36:
8 |   [@@@ocaml.ppwarning "Pp warning2!"]
                          ^^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning2!
|}]
[%%expect.error {|
Lines 1-9, characters 0-3:
1 | module X = struct
2 |   [@@@ocaml.warning "-22"]
3 |
4 |   [@@@ocaml.ppwarning "Pp warning1!"]
5 |
6 |   [@@@ocaml.warning "+22"]
7 |
8 |   [@@@ocaml.ppwarning "Pp warning2!"]
9 | end
Error: Illegal shadowing of included module "X/2" by "X/1".
Lines 1-11, characters 0-3:
 1 | module X: sig
 2 |   type t [@@ocaml.deprecated]
 3 |   type s [@@ocaml.deprecated]
 4 |   type u [@@ocaml.deprecated]
 5 |   val x: t [@@ocaml.deprecated]
...
 8 |   type s
 9 |   type u
10 |   let x = 0
11 | end..
  Module "X/2" came from this include.
Lines 1-3, characters 0-24:
1 | module rec M :
2 |   (sig val x: X.t end)[@ocaml.warning "-3"] =
3 |   struct let x = X.x end
  The module "M" has no valid type if "X/2" is shadowed.
|}]

let x =
  ((() [@ocaml.ppwarning "Pp warning 1!"]) [@ocaml.warning "-22"])
    [@ocaml.ppwarning  "Pp warning 2!"]
;;
[%%expect.warn {|
Line 3, characters 23-38:
3 |     [@ocaml.ppwarning  "Pp warning 2!"]
                           ^^^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning 2!
|}]

type t =
  ((unit [@ocaml.ppwarning "Pp warning 1!"]) [@ocaml.warning "-22"])
  [@ocaml.ppwarning  "Pp warning 2!"]
  [@@ocaml.ppwarning "Pp warning 3!"]
;;
[%%expect.warn {|
Line 4, characters 21-36:
4 |   [@@ocaml.ppwarning "Pp warning 3!"]
                         ^^^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning 3!

Line 3, characters 21-36:
3 |   [@ocaml.ppwarning  "Pp warning 2!"]
                         ^^^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning 2!

Line 4, characters 21-36:
4 |   [@@ocaml.ppwarning "Pp warning 3!"]
                         ^^^^^^^^^^^^^^^
Warning 22 [preprocessor]: Pp warning 3!
|}]

let ([][@ocaml.ppwarning "XX"]) = []
;;
[%%expect.warn {|
Line 1, characters 25-29:
1 | let ([][@ocaml.ppwarning "XX"]) = []
                             ^^^^
Warning 22 [preprocessor]: XX

Line 1, characters 4-31:
1 | let ([][@ocaml.ppwarning "XX"]) = []
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "_::_"
|}]
let[@ocaml.warning "-8-22"] ([][@ocaml.ppwarning "XX"]) = []
;;
