(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-arrays/opaque_array_kinds.ml, an expect test. *)

(* Array primitives used on a type that isn't visibly an array type: the
   operation then needs the element type to be a value, and can't work
   without an element type. (The cases of [array_type_kind_errors.ml], which
   this harness doesn't run.) *)

type ('a : any mod separable) t
[%%expect.type {|
type ('a : any separable) t
|}]

external unsafe_get : ('a : any mod separable). 'a t -> int -> 'a
  = "%array_unsafe_get"
[@@layout_poly]
[%%expect.type {|
external unsafe_get : ('a : any separable). 'a t -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
|}]
external length : ('a : any mod separable). 'a t -> int
  = "%array_length"
[@@layout_poly]
[%%expect.type {|
external length : ('a : any separable). 'a t -> int = "%array_length"
  [@@layout_poly]
|}]


let f a i : string = unsafe_get a i
[%%expect.type {|
val f : string t -> int -> string
|}]


let bad a i : int64_u = unsafe_get a i
[%%expect.type {|
val bad : int64_u t -> (int -> int64_u) @ local
|}]


let bad a = length a
[%%expect.error {|
File "_", line 1, characters 12-20:
Error: This array operation expects an array type, but 'a t does not appear
       to be one. (Hint: it is abstract?)
|}]
[%%expect.type {|
val bad : ('a : value_maybe_null). 'a t -> int
|}]


(* Arrays of elements of abstract types and of addressable layouts. *)
external[@layout_poly] get : ('a : any mod separable).
  'a array -> int -> 'a = "%array_safe_get"
[%%expect.type {|
external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
|}]
type abs
[%%expect.type {|
type abs
|}]
type ad : float64 addressable
[%%expect.type {|
type ad : float64 addressable
|}]
let g (a : abs array) = a.(0)
[%%expect.type {|
val g : abs array -> abs
|}]
let h (a : ad array) = get a 0
[%%expect.type {|
val h : ad array -> ad
|}]
let k (x : ad) = x
[%%expect.type {|
val k : ad -> ad
|}]

