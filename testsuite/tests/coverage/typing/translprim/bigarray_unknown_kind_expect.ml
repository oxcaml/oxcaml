(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/translprim/bigarray_unknown_kind_expect.ml, an expect test. *)

(* Bigarray accesses whose types don't say what the element kind or the
   layout of the bigarray is use generic code. *)

(* The type of the bigarray is a type variable. *)
external get : 'x -> int -> 'a = "%caml_ba_ref_1"
[%%expect.type {|
external get : 'x -> int -> 'a = "%caml_ba_ref_1"
|}]
let f a = (get a 1 : float)
[%%expect.type {|
val f : 'a -> float
|}]


(* The layout type isn't a layout. *)
open Bigarray
[%%expect.type {|

|}]
let get' (a : (float, float64_elt, float64_elt) Array1.t) i = Array1.get a i
[%%expect.error {|
File "_", line 1, characters 48-54:
Error: Unbound module Array1
Hint:    Did you mean Array?
|}]

