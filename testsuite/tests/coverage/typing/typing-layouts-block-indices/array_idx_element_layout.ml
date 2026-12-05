(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-block-indices/array_idx_element_layout.ml, an expect test. *)

(* The array block index primitive is specialized to the layout of the
   array's elements: elements that are values, and unboxed products in which a
   non-value comes before a value, which are not supported yet. *)
external idx : ('a : any mod separable). int -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx" [@@layout_poly]
[%%expect.type {|
external idx : ('a : any separable). int -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx" [@@layout_poly]
|}]
let g i : (int array, int) idx_mut = idx i
[%%expect.type {|
val g : int -> (int array, int) idx_mut
|}]


type r = #{ a : float#; b : int }
[%%expect.type {|
type r = #{ a : float#; b : int; }
|}]
let f i : (r array, r) idx_mut = idx i
[%%expect.error {|
File "_", line 1, characters 33-38:
Error: Block indices into arrays of unboxed products containing a
       non-value before a value are not yet supported.
|}]
[%%expect.type {|
val f : int -> (r array, r) idx_mut
|}]

