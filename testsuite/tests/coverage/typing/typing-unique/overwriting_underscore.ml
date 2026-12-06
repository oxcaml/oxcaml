(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-unique/overwriting_underscore.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let overwriting t = overwrite_ t with (a, b)
[%%expect.error {|
File "_", line 1, characters 20-44:
Error: The overwriting extension is disabled
       To enable it, pass the '-extension overwriting' flag
|}]
