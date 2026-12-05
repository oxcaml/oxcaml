(* TEST
 flags = "-extension include_functor -w +a";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-modules/include_functor.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Test 1: Basic usage in structs *)
module type S = sig
  type t
  val x : t
end
[%%expect.type {|
module type S = sig type t val x : t end
|}]

module F1 (X : S) = struct
  let y = X.x
end
[%%expect.type {|
module F1 : functor (X : S) -> sig val y : X.t end
|}]

module M1 = struct
  type t = int
  let x = 5

  include functor F1
end
[%%expect.type {|
module M1 : sig type t = int val x : int val y : int end
|}]

let () = assert Int.(equal M1.y 5)
[%%expect.type {|

|}]
;;

(* Test 10: nondep_supertype: Get good error if we need a name for the
   parameter. *)
module F10 (X : Set.OrderedType) = struct
  let s : Set.Make(X).t = assert false
end
[%%expect.type {|
module F10 : functor (X : Set.OrderedType) -> sig val s : Set.Make(X).t end
|}]

module M10 = struct
  type t = T
  let compare _ _ = 0
  include functor F10
end
[%%expect.warn {|
File "_", line 1, characters 11-12:
Warning 37 [unused-constructor]: unused constructor T.
|}]
[%%expect.error {|
File "_", line 3, characters 18-21:
Error: This functor has type
       functor (X : Set.OrderedType) -> sig val s : Set.Make(X).t end
       The parameter cannot be eliminated in the result type.
       This functor can't be included directly; please apply it to an explicit argument.
|}]
;;

(* Test 13: Check that we reject uses in recursive module signatures *)
module type S13 = sig val foo : int end
[%%expect.type {|
module type S13 = sig val foo : int end
|}]

module type F13 = S -> S13
[%%expect.type {|
module type F13 = S -> S13
|}]

module rec G : sig
  type t
  val x : t
  include functor F13
end = struct
  type t = int
  let x = 3
  let foo = x
end
[%%expect.error {|
File "_", line 3, characters 2-21:
Error: Including a functor is not supported in recursive module signatures 
|}]
;;

(* Test 14: Check that we reject including a functor with multiple arguments *)
module F14 (X : S) (Y : S) = struct
  let z = (X.x, Y.x)
end
[%%expect.type {|
module F14 : functor (X : S) (Y : S) -> sig val z : X.t * Y.t end
|}]

module M14 = struct
  type t = int
  let x : t = 5

  include functor F14
end
[%%expect.error {|
File "_", line 4, characters 18-21:
Error: The type of this functor's result is not includable; it is
       functor (Y : S) -> sig val z : X.t * Y.t end
|}]
;;

module F14_2 (X : S) () () = struct
  let z = X.x
end
[%%expect.type {|
module F14_2 : functor (X : S) () () -> sig val z : X.t end
|}]

module M14_2 = struct
  type t = int
  let x : t = 5

  include functor F14_2
end
[%%expect.error {|
File "_", line 4, characters 18-23:
Error: The type of this functor's result is not includable; it is
       functor () () -> sig val z : X.t end
|}]
;;

(* Test 17: Functors whose types don't begin with a normal applicative parameter
   are rejected. *)
module type S17 = sig
  type t
  val x : t
end
[%%expect.type {|
module type S17 = sig type t val x : t end
|}]

module type F17_1 = functor () -> S17
[%%expect.type {|
module type F17_1 = functor () -> S17
|}]

module type G17 = sig
  include functor F17_1
end
[%%expect.error {|
File "_", line 1, characters 18-23:
Error: The type of this functor is: functor () -> S17. 
       Its parameter is not a signature.
|}]
;;
