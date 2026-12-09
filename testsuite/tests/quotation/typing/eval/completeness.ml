(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

#syntax quotations on

(* Test the completeness holes of type inference with [eval]. *)

(* [eval] stub *)
open (struct
  let eval x = x |> Obj.magic_many |> Obj.magic
end : sig
  val eval : 'a expr @ once -> 'a eval
end)
[%%expect.type {|
|}]

let f x = eval x
[%%expect.error {|
File "_", line 1, characters 10-14:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

let f (x : <[int]> expr) = eval x
[%%expect.error {|
File "_", line 1, characters 27-31:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

let f x : int = eval x
[%%expect.error {|
File "_", line 1, characters 16-20:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(** Unification **)

(* Type constructors *)
let f x : int = eval x
[%%expect.error {|
File "_", line 1, characters 16-20:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

let f x : int list = eval x
[%%expect.error {|
File "_", line 1, characters 21-25:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

let f x : 'a list = eval x
[%%expect.error {|
File "_", line 1, characters 20-24:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

let f (type t) x : t = eval x
[%%expect.error {|
File "_", line 1, characters 23-27:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(* Arrows *)
let f x : string -> int = eval x
[%%expect.error {|
File "_", line 1, characters 26-30:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]
let f x : 'a -> 'b = eval x
[%%expect.error {|
File "_", line 1, characters 21-25:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(* Tuples *)
let f x : int * string = eval x
[%%expect.error {|
File "_", line 1, characters 25-29:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]
let f x : 'a * 'b = eval x
[%%expect.error {|
File "_", line 1, characters 20-24:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(* Unboxed tuples *)
let f x : #(int * float#) = (x : _ eval)
[%%expect.type {|
val f : #(int * float#) -> #(int * float#)
|}]
let f x : #('a * 'b) = (x : _ eval)
[%%expect.error {|
File "_", line 1, characters 23-35:
Error: This expression has type 'c eval
       but an expression was expected of type #('a * 'b)
|}]
[%%expect.type {|
|}]

(* Objects *)
let f x : <a: int; b: string> = eval x
[%%expect.error {|
File "_", line 1, characters 32-36:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]
let f x : <a: int; b: string; ..> = eval x
[%%expect.error {|
File "_", line 1, characters 36-40:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(* Polymorphic variants *)
let f x : [ `A of int | `B of string | `C ] = eval x
[%%expect.error {|
File "_", line 1, characters 46-50:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]
let f x : [> `A of int | `B of string | `C ] = eval x
[%%expect.error {|
File "_", line 1, characters 47-51:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]
let f x : [< `A of int | `B of string | `C ] = eval x
[%%expect.error {|
File "_", line 1, characters 47-51:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(* Quantifiers *)
let f x : ('a. 'a -> 'a) -> int = eval x
[%%expect.error {|
File "_", line 1, characters 34-38:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(* Package types *)
let f x : (module Map.OrderedType with type t = int) -> unit = eval x
[%%expect.error {|
File "_", line 1, characters 63-67:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

(** Subsumption **)

module F (M : sig
  val x : 'a eval
end ) : sig
  val x : int
end = M
[%%expect.type {|
module F : functor (M : sig val x : 'a eval end) -> sig val x : int end
|}]

module F (M : sig
  val x : 'a eval
end ) : sig
  val x : 'b list
end = M
[%%expect.error {|
File "_", line 4, characters 6-7:
Error: Signature mismatch:
       Modules do not match:
         sig val x : 'a eval end
       is not included in
         sig val x : 'b list end
       Values do not match:
         val x : 'a eval
       is not included in
         val x : 'b list
       The type 'a eval is not compatible with the type 'b list
       File "<phrase_24>", line 3, characters 2-17: Expected declaration
       File "<phrase_24>", line 1, characters 2-17: Actual declaration
|}]
[%%expect.type {|
|}]

(* should pass: [eval] is surjective *)
module F (M : sig
  val x : 'a eval
end ) : sig
  val x : 'b
end = M
[%%expect.error {|
File "_", line 4, characters 6-7:
Error: Signature mismatch:
       Modules do not match:
         sig val x : 'a eval end
       is not included in
         sig val x : 'b end
       Values do not match: val x : 'a eval is not included in val x : 'b
       The type 'a eval is not compatible with the type 'b
       File "<phrase_25>", line 3, characters 2-12: Expected declaration
       File "<phrase_25>", line 1, characters 2-17: Actual declaration
|}]
[%%expect.type {|
|}]

(* should fail *)
module F (M : sig
  val x : int
end ) : sig
  val x : 'a eval
end = M
[%%expect.error {|
File "_", line 4, characters 6-7:
Error: Signature mismatch:
       Modules do not match:
         sig val x : int end
       is not included in
         sig val x : 'a eval end
       Values do not match: val x : int is not included in val x : 'a eval
       The type int is not compatible with the type 'a eval
       File "<phrase_26>", line 3, characters 2-17: Expected declaration
       File "<phrase_26>", line 1, characters 2-13: Actual declaration
|}]
[%%expect.type {|
|}]
