(* TEST
 flags = "-strict-sequence";
 oxpect;
*)

(* From testsuite/tests/typing-core-bugs/unit_fun_hints.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let _ =
   print_int 3;
   print_newline;    (* missing unit argument *)
   print_int 5
[%%expect.error {|
File "_", line 2, characters 3-16:
Error: The value print_newline has type unit -> unit
       but an expression was expected of type unit
       because it is in the left-hand side of a sequence
       Hint: Did you forget to provide () as argument?
|}]

(* We use -strict-sequence for this test: otherwise only a warning is produced
   about print_newline not being of type unit *)
;;

