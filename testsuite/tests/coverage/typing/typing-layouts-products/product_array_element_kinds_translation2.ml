(* TEST
 flags = "-extension layouts_alpha -extension small_numbers -extension simd_beta";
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

(* Arrays can't contain [void]s, inside products or not. *)
type v : void
[%%expect.type {|
type v : void
|}]

let f (x : #(string * v)) = make_vect 42 x
[%%expect.error {|
File "_", line 1, characters 28-42:
Error: Types whose layout contains [void] are not yet supported in arrays.
|}]
[%%expect.type {|
val f : #(string * v) -> #(string * v) array
|}]
