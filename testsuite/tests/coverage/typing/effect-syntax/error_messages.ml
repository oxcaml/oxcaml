(* TEST
  flags += "-keywords 5.3";
  oxpect;
*)

(* From testsuite/tests/effect-syntax/error_messages.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let () = match () with
  | () -> ()
  | effect A, [k] -> ()
[%%expect.error {|
File "_", line 2, characters 14-17:
Error: Invalid continuation pattern: only variables and _ are allowed .
|}]


let () = match [] with
  | _ -> ()
  | [effect A, k] -> ()
[%%expect.error {|
File "_", line 2, characters 5-16:
Error: Effect patterns must be at the top level of a match case.
|}]

