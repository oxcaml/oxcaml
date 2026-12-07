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

let[@zero_alloc] g x = [x]
[%%expect.error {|
Line 1, characters 5-15:
1 | let[@zero_alloc] g x = [x]
         ^^^^^^^^^^
Error: Annotation check for zero_alloc failed on function Program.g (camlProgram__g_1_3_code).

Line 1, characters 23-26:
1 | let[@zero_alloc] g x = [x]
                           ^^^
Error: allocation of 24 bytes
|}]
