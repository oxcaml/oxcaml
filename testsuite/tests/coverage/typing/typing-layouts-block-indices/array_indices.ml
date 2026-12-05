(* TEST
 flags = "-extension layouts_beta";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-block-indices/array_indices.ml, an expect test. *)

(* Indices into arrays, of elements of various layouts. *)
external idx : ('a : any mod separable). int -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx" [@@layout_poly]
[%%expect.type {|
external idx : ('a : any separable). int -> ('a array, 'a) idx_mut
  = "%unsafe_array_idx" [@@layout_poly]
|}]
let f i : (string array, string) idx_mut = idx i
[%%expect.type {|
val f : int -> (string array, string) idx_mut
|}]
let g i : (float# array, float#) idx_mut = idx i
[%%expect.type {|
val g : int -> (float# array, float#) idx_mut
|}]
let h i : (#(int * float#) array, #(int * float#)) idx_mut = idx i
[%%expect.type {|
val h : int -> (#(int * float#) array, #(int * float#)) idx_mut
|}]


(* An index can be deepened into a field of an unboxed record. *)
type r = #{ a : int; b : string }
[%%expect.type {|
type r = #{ a : int; b : string; }
|}]
let deep (i : (r array, r) idx_mut) = (.idx_mut(i).#a)
[%%expect.type {|
val deep : (r array, r) idx_mut -> (r array, int) idx_mut
|}]

