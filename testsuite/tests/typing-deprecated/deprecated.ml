(* TEST
 oxpect;
*)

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
File "_", line 4, characters 9-10:
Alert deprecated: t
|}]

type t = X.t
;;
[%%expect.warn {|
File "_", line 1, characters 9-12:
Alert deprecated: X.t
|}]

let x = X.x
;;
[%%expect.warn {|
File "_", line 1, characters 8-11:
Alert deprecated: X.x
|}]

(* Patterns *)

let (_, foo [@deprecated], _) = 1, (), 3
;;
foo;;
[%%expect.warn {|
File "_", line 1, characters 0-3:
Alert deprecated: foo
|}]

let (_, foo, bar) [@deprecated] = 1, (), 3
;;
foo;;

let f = function
  | bar, cho [@deprecated], _ -> cho + 1
;;
[%%expect.warn {|
File "_", line 1, characters 33-36:
Alert deprecated: cho
|}]

class c (_, (foo [@deprecated] : int)) =
  object
    val h = foo
  end
;;
[%%expect.warn {|
File "_", line 2, characters 12-15:
Alert deprecated: foo
|}]

(* Type declarations *)

type t = X.t * X.s
;;
[%%expect.warn {|
File "_", line 1, characters 9-12:
Alert deprecated: X.t
File "_", line 1, characters 15-18:
Alert deprecated: X.s
|}]

type t = X.t * X.s [@@ocaml.warning "-3"]
;;

type t1 = X.t [@@ocaml.warning "-3"]
and t2 = X.s
;;
[%%expect.warn {|
File "_", line 1, characters 9-12:
Alert deprecated: X.s
|}]

type t = A of t [@@ocaml.deprecated]
;;
[%%expect.warn {|
File "_", line 1, characters 14-15:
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
File "_", line 1, characters 39-42:
Alert deprecated: X.s
|}]


type t = A of (t [@ocaml.warning "-3"])
  [@@ocaml.deprecated]
;;

(* Pattern expressions *)

let _ = function (_ : X.t) -> ()
;;
[%%expect.warn {|
File "_", line 1, characters 22-25:
Alert deprecated: X.t
|}]

let _ = function (_ : X.t)[@ocaml.warning "-3"] -> ()
;;


(* Module expressions and module declarations *)

module M = struct let x = X.x end
;;
[%%expect.warn {|
File "_", line 1, characters 26-29:
Alert deprecated: X.x
|}]

module M = (struct let x = X.x end)[@ocaml.warning "-3"]
;;

module M = struct let x = X.x end [@@ocaml.warning "-3"]
;;


module rec M : sig val x: X.t end = struct let x = X.x end
[%%expect.warn {|
File "_", line 1, characters 26-29:
Alert deprecated: X.t
File "_", line 1, characters 51-54:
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
File "_", line 2, characters 17-20:
Alert deprecated: X.x
|}]

(* Module type expressions and module type declarations *)

module type S = sig type t = X.t end
;;
[%%expect.warn {|
File "_", line 1, characters 29-32:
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
File "_", line 1, characters 28-31:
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
File "_", line 1, characters 33-36:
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
File "_", line 1, characters 22-25:
Alert deprecated: X.t
|}]

external foo: unit -> X.t = "foo"[@@ocaml.warning "-3"]
;;


(* Eval *)
;;
X.x
;;
[%%expect.warn {|
File "_", line 1, characters 0-3:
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
File "_", line 1, characters 5-6:
Alert deprecated: module D
|}]

open D [@@ocaml.warning "-3"]
;;

include D
;;
[%%expect.warn {|
File "_", line 1, characters 8-9:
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
File "_", line 1, characters 9-12:
Alert deprecated: X.t
|}]

type ext +=
  | C of X.t
  [@@ocaml.warning "-3"]
;;


exception Foo of X.t
;;
[%%expect.warn {|
File "_", line 1, characters 17-20:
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
File "_", line 1, characters 9-12:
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
File "_", line 2, characters 7-10:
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
File "_", line 2, characters 7-10:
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
File "_", line 2, characters 10-13:
Alert deprecated: X.t
|}]


(* Test for ocaml.ppwarning, and its interactions with ocaml.warning *)


[@@@ocaml.ppwarning "Pp warning!"]
;;
[%%expect.warn {|
File "_", line 1, characters 20-33:
Warning 22 [preprocessor]: Pp warning!
|}]


let x = () [@ocaml.ppwarning "Pp warning 1!"]
    [@@ocaml.ppwarning  "Pp warning 2!"]
;;
[%%expect.warn {|
File "_", line 1, characters 24-39:
Warning 22 [preprocessor]: Pp warning 2!
File "_", line 1, characters 29-44:
Warning 22 [preprocessor]: Pp warning 1!
|}]

type t = unit
    [@ocaml.ppwarning "Pp warning!"]
;;
[%%expect.warn {|
File "_", line 1, characters 22-35:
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
File "_", line 7, characters 22-36:
Warning 22 [preprocessor]: Pp warning2!
|}]
[%%expect.error {|
File "_", lines 1-8, characters 0-3:
Error: Illegal shadowing of included module X/2 by X/1.
File "_", lines 1-10, characters 0-3:
  Module X/2 came from this include.
File "_", lines 1-2, characters 0-24:
  The module M has no valid type if X/2 is shadowed.
|}]

let x =
  ((() [@ocaml.ppwarning "Pp warning 1!"]) [@ocaml.warning "-22"])
    [@ocaml.ppwarning  "Pp warning 2!"]
;;
[%%expect.warn {|
File "_", line 2, characters 23-38:
Warning 22 [preprocessor]: Pp warning 2!
|}]

type t =
  ((unit [@ocaml.ppwarning "Pp warning 1!"]) [@ocaml.warning "-22"])
  [@ocaml.ppwarning  "Pp warning 2!"]
  [@@ocaml.ppwarning "Pp warning 3!"]
;;
[%%expect.warn {|
File "_", line 3, characters 21-36:
Warning 22 [preprocessor]: Pp warning 3!
File "_", line 2, characters 21-36:
Warning 22 [preprocessor]: Pp warning 2!
File "_", line 3, characters 21-36:
Warning 22 [preprocessor]: Pp warning 3!
|}]

let ([][@ocaml.ppwarning "XX"]) = []
;;
[%%expect.warn {|
File "_", line 1, characters 25-29:
Warning 22 [preprocessor]: XX
File "_", line 1, characters 4-31:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: _::_
|}]
let[@ocaml.warning "-8-22"] ([][@ocaml.ppwarning "XX"]) = []
;;
