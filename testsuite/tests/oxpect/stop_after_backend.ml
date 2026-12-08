(* TEST
 oxpect;
*)

(* Compiled, with the backend's errors (the item they are about is left out,
   as in the toplevel), but not linked or run. *)
[@@@oxpect.stop_after "backend"]

let f x = x + 1
[%%expect.type {|

val f : int -> int
|}]
[%%expect.lambda {|
f = (function {nlocal = 0} x[value<int>] : int (%int_add x 1))
|}]

let () = print_endline "running"

let[@zero_alloc] g x = [x]
[%%expect.error {|
Line 3, characters 5-15:
3 | let[@zero_alloc] g x = [x]
         ^^^^^^^^^^
Error: Annotation check for zero_alloc failed on function Program.g (camlProgram__g_1_3_code).

Line 3, characters 23-26:
3 | let[@zero_alloc] g x = [x]
                           ^^^
Error: allocation of 24 bytes
|}]
