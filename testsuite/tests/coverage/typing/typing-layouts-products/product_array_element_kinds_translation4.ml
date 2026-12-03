(* TEST
 flags = "-extension layouts_alpha -extension small_numbers -extension simd_beta";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-products/product_array_element_kinds.ml: items
   of it whose translation oxpect reaches only when no later item fails in
   translation (oxpect translates the items of a file last to first, and stops
   at the first error), converted to oxpect. *)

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
