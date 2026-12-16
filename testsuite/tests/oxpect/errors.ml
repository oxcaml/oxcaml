(* TEST
 oxpect;
*)

(* An item with a type error is reported in [%%expect.error] and left out:
   the following items are still type-checked, compiled and run. *)

let x : int = "not an int"
[%%expect.error {|
File "_", line 1, characters 14-26:
Error: This constant has type string but an expression was expected of type
         int
|}]

let y = x + 1
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Unbound value x
|}]

let z = 10
[%%expect.type {|
val z : int
|}]

let () = print_endline "still running"
[%%expect.output {|
still running
|}]
