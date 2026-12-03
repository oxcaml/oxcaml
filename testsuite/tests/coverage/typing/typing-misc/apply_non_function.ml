(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/apply_non_function.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let print_lines = List.iter print_endline
[%%expect.type {|
val print_lines : string list -> unit
|}]

let () =
  print_lines (List.map string_of_int [ 1; 2; 3; 4; 5 ])
  print_endline "foo"
[%%expect.error {|
File "_", lines 1-2, characters 2-15:
Error: The function print_lines has type string list -> unit
       It is applied to too many arguments
File "_", line 1, characters 55-57:
  Hint: Did you forget a ';'?
File "_", line 2, characters 2-15:
  This extra argument is not expected.
|}]


