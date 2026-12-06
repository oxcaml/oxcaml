(* TEST
 {
   bytecode;
 }
 {
   native;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/translprim/bigarray_unknown_kind.ml. *)

(* Bigarray accesses whose types don't say what the element kind or the
   layout of the bigarray is use generic code, which gives the same results
   as specialized code. *)

open Bigarray

let a = Array1.of_array float64 c_layout [| 1.5; 2.5 |]

(* The type of the bigarray is a type variable. *)
external get : 'x -> int -> 'a = "%caml_ba_ref_1"
let () = Printf.printf "%g\n" (get a 1 : float)

(* The layout type isn't a layout. *)
let get' (a : (float, float64_elt, float64_elt) Array1.t) i = Array1.get a i
let () =
  Printf.printf "%g\n"
    (get' (Obj.magic a : (float, float64_elt, float64_elt) Array1.t) 0)
