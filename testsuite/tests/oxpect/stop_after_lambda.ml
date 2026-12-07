(* TEST
 oxpect;
*)

(* Stops after Lambda: no backend errors or output. *)
[@@@oxpect.stop_after "lambda"]

let f x = x + 1
[%%expect.type {|

val f : int -> int
|}]
[%%expect.lambda {|
f = (function {nlocal = 0} x[value<int>] : int (%int_add x 1))
|}]

let () = print_endline "running"

let[@zero_alloc] g x = [x]
