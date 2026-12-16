(* TEST
 oxpect;
*)

(* An exception that escapes an item ends the program: the runtime's message
   and the exit status are recorded after that item, and later items don't
   run. *)

exception E of int

let () = try raise (E 1) with E n -> Printf.printf "caught %d\n" n
[%%expect.output {|
caught 1
|}]

let () = raise (E 2)
[%%expect.output {|
Fatal error: exception Program.E(2)
[Process exit 2]
|}]

let () = print_endline "not reached"
