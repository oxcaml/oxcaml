(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Regression test for a bug where the poly instantiations would be generated in
   the wrong order so [use_id] couldn't see the code for [id]. *)

let (a, b) =
  let poly_ id x = x in
  let poly_ use_id x = id x in
  let a = use_id 1 in
  let b = use_id 2 in
  (a, b)

[%%expect.type {|
val a : int
val b : int
|}]
