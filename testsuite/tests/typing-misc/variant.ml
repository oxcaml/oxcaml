(* TEST
 oxpect;
*)

(* PR#6394 *)

module rec X : sig
 type t = int * bool
end = struct
 type t = A | B
 let f = function A | B -> 0
end;;
[%%expect.error {|
File "_", lines 2-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = X.t = A | B val f : t -> int end
       is not included in
         sig type t = int * bool end
       Type declarations do not match:
         type t = X.t = A | B
       is not included in
         type t = int * bool
       The type X.t is not equal to the type int * bool
       File "<phrase_0>", line 1, characters 1-20: Expected declaration
       File "<phrase_0>", line 3, characters 1-15: Actual declaration
|}]
[%%expect.type {|
|}];;


(* PR#7838 *)

module Make (X : sig val f : [ `A ] -> unit end) = struct
 let make f1 f2 arg = match arg with `A -> f1 arg; f2 arg
 let f = make X.f (fun _ -> ())
end;;
[%%expect.type {|
module Make :
  functor (X : sig val f : [ `A ] -> unit end) ->
    sig
      val make : (([< `A ] as 'a) -> 'b) -> ('a -> 'c) -> 'a -> 'c
      val f : [ `A ] -> unit
    end
|}]


(* reexport *)
type ('a,'b) def = X of int constraint 'b = [> `A]

type arity = (int, [`A]) def = X of int;;
[%%expect.error {|
File "_", line 1, characters 0-39:
Error: This variant or record definition does not match that of type
         (int, [ `A ]) def
       They have different arities.
|}]
[%%expect.type {|
|}]

type ('a,'b) ct = (int,'b) def = X of int;;
[%%expect.error {|
File "_", line 1, characters 0-41:
Error: This variant or record definition does not match that of type
         (int, [> `A ]) def
       Their parameters differ:
       The type int is not equal to the type 'a
|}]
[%%expect.type {|
|}]

type ('a,'b) kind = ('a, 'b) def = {a:int} constraint 'b = [> `A];;
[%%expect.error {|
File "_", line 1, characters 0-65:
Error: This variant or record definition does not match that of type
         ('a, [> `A ]) def
       The original is a variant, but this is a record.
|}]
[%%expect.type {|
|}]

type d = X of int | Y of int

type missing = d = X of int
[%%expect.error {|
File "_", line 1, characters 0-27:
Error: This variant or record definition does not match that of type d
       An extra constructor, Y, is provided in the original definition.
|}]
[%%expect.type {|
|}]

type wrong_type = d = X of float
[%%expect.error {|
File "_", line 1, characters 0-32:
Error: This variant or record definition does not match that of type d
       1. Constructors do not match:
         X of int
       is not the same as:
         X of float
       The type int is not equal to the type float
       2. An extra constructor, Y, is provided in the original definition.
|}]
[%%expect.type {|
|}]

type mono = Foo of float
type unboxed = mono = Foo of float [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-46:
Error: This variant or record definition does not match that of type mono
       Their internal representations differ:
       this definition uses unboxed representation.
|}]
[%%expect.type {|
|}]

type perm = d = Y of int | X of int
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: This variant or record definition does not match that of type d
       Constructors X and Y have been swapped.
|}]
[%%expect.type {|
|}]

module M : sig
  type t = Foo of int
end = struct
  type t = Foo : int -> t
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo : int -> t end
       is not included in
         sig type t = Foo of int end
       Type declarations do not match:
         type t = Foo : int -> t
       is not included in
         type t = Foo of int
       Constructors do not match:
         Foo : int -> t
       is not the same as:
         Foo of int
       The first has explicit return type and the second doesn't.
       File "<phrase_12>", line 1, characters 2-21: Expected declaration
       File "<phrase_12>", line 3, characters 2-25: Actual declaration
|}]
[%%expect.type {|
|}]
