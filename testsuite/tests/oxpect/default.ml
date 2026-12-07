(* TEST
 oxpect;
*)

(* Without [@@@oxpect.stop_after], the test is compiled, linked and run. *)

let f x = x + 1
[%%expect.type {|
val f : int -> int
|}]
[%%expect.lambda {|
f = (function {nlocal = 0} x[value<int>] : int (%int_add x 1))
|}]

let () = print_endline "running"
[%%expect.output {|
running
|}]
