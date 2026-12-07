(* TEST
 oxpect;
*)

(* Stops after type checking: types are shown, but neither Lambda (not
   computed), backend errors nor output. *)
[@@@oxpect.stop_after "typing"]

let f x = x + 1
[%%expect.type {|

val f : int -> int
|}]

let () = print_endline "running"

let[@zero_alloc] g x = [x]
