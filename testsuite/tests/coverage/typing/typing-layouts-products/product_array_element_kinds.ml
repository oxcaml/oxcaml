(* TEST
 flags = "-extension layouts_alpha -extension small_numbers -extension simd_beta";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-products/product_array_element_kinds.ml, an expect test. *)

(* Arrays of unboxed products are either scanned by the GC, when every
   element of the product is a value, or ignored by it, when every element is
   ignored by the GC. *)

external[@layout_poly] make_vect : ('a : any mod separable).
  int -> 'a -> 'a array = "%makearray_dynamic"
[%%expect.type {|
external make_vect : ('a : any separable). int -> 'a -> 'a array
  = "%makearray_dynamic" [@@layout_poly]
|}]


(* GC-ignorable products may contain untagged and unboxed integers... *)
let f (x : #(int * nativeint_u * int#)) = make_vect 42 x
[%%expect.type {|
val f : #(int * nativeint_u * int#) -> #(int * nativeint_u * int#) array
|}]


(* ...and vectors, as long as they are pairs or quadruples of 128-bit
   vectors. *)
let f (x : #(int8x16# * int8x16#)) = make_vect 42 x
[%%expect.type {|
val f : #(int8x16# * int8x16#) -> #(int8x16# * int8x16#) array
|}]
let f (x : #(int8x16# * int8x16# * int8x16# * int8x16#)) = make_vect 42 x
[%%expect.type {|
val f :
  #(int8x16# * int8x16# * int8x16# * int8x16#) ->
  #(int8x16# * int8x16# * int8x16# * int8x16#) array
|}]


let f (x : #(int * int32x4#)) = make_vect 42 x
[%%expect.type {|
val f : #(int * int32x4#) -> #(int * int32x4#) array
|}]


let f (x : #(int * mask#)) = make_vect 42 x
[%%expect.type {|
val f : #(int * mask#) -> #(int * mask#) array
|}]


(* A product that mixes values with non-values is neither. *)
let f (x : #(string * float#)) = make_vect 42 x
[%%expect.type {|
val f : #(string * float#) -> #(string * float#) array
|}]


(* Arrays can't contain [void]s, inside products or not. *)
type v : void
[%%expect.type {|
type v : void
|}]

let f (x : #(string * v)) = make_vect 42 x
[%%expect.type {|
val f : #(string * v) -> #(string * v) array
|}]

let f (x : #(int * v)) = make_vect 42 x
[%%expect.error {|
File "_", line 1, characters 25-39:
Error: Types whose layout contains [void] are not yet supported in arrays.
|}]
[%%expect.type {|
val f : #(int * v) -> #(int * v) array
|}]


(* Arrays of unboxed vectors are arrays of their own kind. (For 512-bit
   vectors, see [typing-simd/vec512_bytecode.ml].) *)
external[@layout_poly] get : ('a : any mod separable).
  'a array -> int -> 'a = "%array_safe_get"
[%%expect.type {|
external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
|}]
let f (a : int8x16# array) = get a 0
[%%expect.type {|
val f : int8x16# array -> int8x16#
|}]
let f (a : int8x32# array) = get a 0
[%%expect.type {|
val f : int8x32# array -> int8x32#
|}]


(* Records can have fields of product layouts whose types are type
   variables. *)
type ('a : (value & float64) & value) r = { x : 'a; y : string }
[%%expect.type {|
type ('a : (value & float64) & value) r = { x : 'a; y : string; }
|}]
let f (r : _ r) = r
[%%expect.type {|
val f : ('a : (value & float64) & value). 'a r -> 'a r
|}]

