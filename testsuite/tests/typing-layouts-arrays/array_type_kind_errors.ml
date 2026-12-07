(* TEST
 include stdlib_upstream_compatible;
 flambda2;
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a : any mod separable) t

external unsafe_get : ('a : any mod separable). 'a t -> int -> 'a
  = "%array_unsafe_get"
[@@layout_poly]
external unsafe_set : ('a : any mod separable). 'a t -> int -> 'a -> unit
  = "%array_unsafe_set"
[@@layout_poly]
external safe_get : ('a : any mod separable). 'a t -> int -> 'a
  = "%array_safe_get"
[@@layout_poly]
external safe_set : ('a : any mod separable). 'a t -> int -> 'a -> unit
  = "%array_safe_set"
[@@layout_poly]
external length : ('a : any mod separable). 'a t -> int
  = "%array_length"
[@@layout_poly]
external size_in_bytes : ('a : any mod separable). 'a t -> int
  = "%array_element_size_in_bytes"
[@@layout_poly]
[%%expect.type {|
type ('a : any separable) t
external unsafe_get : ('a : any separable). 'a t -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
external unsafe_set : ('a : any separable). 'a t -> int -> 'a -> unit
  = "%array_unsafe_set" [@@layout_poly]
external safe_get : ('a : any separable). 'a t -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
external safe_set : ('a : any separable). 'a t -> int -> 'a -> unit
  = "%array_safe_set" [@@layout_poly]
external length : ('a : any separable). 'a t -> int = "%array_length"
  [@@layout_poly]
external size_in_bytes : ('a : any separable). 'a t -> int
  = "%array_element_size_in_bytes" [@@layout_poly]
|}]

(* Because [%array_unsafe_get] cannot see the array type kind from [a], its
   return type must be value. So this is allowed: *)
let f a i : string = unsafe_get a i
[%%expect.type {|
val f : string t -> (int -> string) @ local
|}]

(* But this is not: *)
let bad a i : int64_u = unsafe_get a i
[%%expect.type {|
val bad : int64_u t -> (int -> int64_u) @ local
|}]

(* [%array_safe_get] is similiar *)
let f a i : string = safe_get a i
[%%expect.type {|
val f : string t -> (int -> string) @ local
|}]

let bad a i : int64_u = safe_get a i
[%%expect.type {|
val bad : int64_u t -> (int -> int64_u) @ local
|}]

(* [%array_unsafe_set] looks at the third parameter type to determine the array
   type kind *)
let f a i (v : string) = unsafe_set a i v
[%%expect.type {|
val f : string t -> (int -> string -> unit) @ local
|}]

let bad a i (v : int64_u) = unsafe_set a i v
[%%expect.type {|
val bad : int64_u t -> (int -> int64_u -> unit) @ local
|}]

(* [%array_safe_set] is similiar *)
let f a i (v : string) = safe_set a i v
[%%expect.type {|
val f : string t -> int -> string -> unit
|}]

let bad a i (v : int64_u) = safe_set a i v
[%%expect.type {|
val bad : int64_u t -> (int -> int64_u -> unit) @ local
|}]

(* [%array_length] and [%array_element_size_in_bytes] require that the array
   type be visible *)
let bad a = length a
[%%expect.type {|
val bad : 'a t -> int
|}]

let bad a = size_in_bytes a
[%%expect.type {|
val bad : ('a : value_maybe_null). 'a t -> int
|}]

(* Here is a more realistic failing example: *)
module M : sig
  type t
  val t : t
  external unsafe_get : t -> int -> int64_u = "%array_unsafe_get"
end = struct
  type t = int64_u array
  let t = [| #0L |]
  external unsafe_get : t -> int -> int64_u = "%array_unsafe_get"
end

let get () : int -> int64_u = M.unsafe_get M.t
[%%expect.type {|
module M :
  sig
    type t
    val t : t
    external unsafe_get : t -> int -> int64_u = "%array_unsafe_get"
  end
val get : unit -> int -> int64_u
|}]

(* When part of the arrow type is behind an alias, it is disallowed by the
   primitive arity check. *)
type abstract_ufloat_array
[%%expect.type {|
type abstract_ufloat_array
|}]

type foo = int -> float#
external array_get : abstract_ufloat_array -> foo = "%array_unsafe_get"
[%%expect.type {|
type foo = int -> float#
external array_get : abstract_ufloat_array -> foo = "%array_unsafe_get"
|}]

type foo = int -> float# -> unit
external array_set : abstract_ufloat_array -> foo = "%array_unsafe_set"
[%%expect.error {|
Line 2, characters 0-71:
2 | external array_set : abstract_ufloat_array -> foo = "%array_unsafe_set"
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Wrong arity for builtin primitive "%array_unsafe_set"
|}]
[%%expect.type {|
type foo = int -> float# -> unit
external array_set : abstract_ufloat_array -> foo = "%array_unsafe_set"
|}]
