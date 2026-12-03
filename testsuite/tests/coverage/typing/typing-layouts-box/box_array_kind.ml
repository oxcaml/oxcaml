(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-box/box_array_kind.ml, an expect test. *)

(* Arrays and lazy values of boxes of non-value types are compiled like
   those of any value. *)
type u : bits64
[%%expect.type {|
type u : bits64
|}]
let f (a : u box array) = a.(0)
[%%expect.type {|
val f : u box array -> u box
|}]


let g (x : u box) = lazy x
[%%expect.type {|
val g : u box -> u box lazy_t
|}]

