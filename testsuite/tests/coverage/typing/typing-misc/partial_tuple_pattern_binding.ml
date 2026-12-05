(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/partial_tuple_pattern_binding.ml, an expect test. *)

(* A partial tuple pattern can bind a tuple with more components. *)

let f () =
  let ((~x, ~y, ..) : (x:int * y:int * z:int)) = (~x:1, ~y:2, ~z:3) in
  x + y
[%%expect.type {|
val f : unit -> int
|}]

