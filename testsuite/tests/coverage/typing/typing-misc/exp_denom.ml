(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-misc/exp_denom.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let _ : int = while false do () done
[%%expect.error {|
File "_", line 1, characters 14-36:
Error: This while expression has type unit
       but an expression was expected of type int
|}]

let _ : int = for _ = 1 to 2 do () done
[%%expect.error {|
File "_", line 1, characters 14-39:
Error: This for expression has type unit
       but an expression was expected of type int
|}]
