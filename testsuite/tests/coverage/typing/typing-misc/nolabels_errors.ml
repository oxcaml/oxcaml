(* TEST
 flags = "-nolabels";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/nolabels_errors.ml, an expect test. *)

(* In classic mode, error messages print function types without labels. *)
let f ~x = x + 1
[%%expect.type {|
val f : x:int -> int
|}]
let g = (f : int)
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The value f has type int -> int but an expression was expected of type
         int
|}]

