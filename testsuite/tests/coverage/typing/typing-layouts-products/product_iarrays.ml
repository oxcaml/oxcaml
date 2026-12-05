(* TEST
 flambda2;
 include stdlib_upstream_compatible;
 {
   oxpect;
 }
*)

(* From testsuite/tests/typing-layouts-products/product_iarrays.ml (expect
   test): the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* safe get indexed by int64_u *)
external[@layout_poly] get : ('a : any mod separable) . 'a iarray -> int64_u -> 'a =
  "%array_safe_get_indexed_by_int64#"
[%%expect.type {|
external get : ('a : any separable). 'a iarray -> int64_u -> 'a
  = "%array_safe_get_indexed_by_int64#" [@@layout_poly]
|}]

let get_bad (x : #(string * float#) iarray) = get x #42L
[%%expect.error {|
File "_", line 1, characters 50-51:
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]
[%%expect.type {|
val get_bad : #(string * float#) iarray -> #(string * float#)
|}]

(* unsafe get indexed by int64_u *)
external[@layout_poly] get : ('a : any mod separable) . 'a iarray -> int64_u -> 'a =
  "%array_unsafe_get_indexed_by_int64#"
[%%expect.type {|
external get : ('a : any separable). 'a iarray -> int64_u -> 'a
  = "%array_unsafe_get_indexed_by_int64#" [@@layout_poly]
|}]
