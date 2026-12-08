(* TEST
 oxpect;
*)

(* The output of the program is recorded in [%%expect.output] after the item
   that printed it, stdout and stderr together. stdout is flushed at the end
   of each item, so within an item, unbuffered stderr output comes first. *)

let () = print_endline "hello"
[%%expect.output {|
hello
|}]

let () =
  Printf.printf "%d %s\n" 42 "forty-two";
  prerr_endline "on stderr"
[%%expect.output {|
on stderr
42 forty-two
|}]

let () = print_string "no newline"
[%%expect.output {|
no newline|}]

let () = print_endline "after"
[%%expect.output {|
after
|}]
