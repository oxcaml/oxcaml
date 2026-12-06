(* TEST
 oxpect;
*)

(* From testsuite/tests/parsing/extension_operators.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let f o x = o##x
[%%expect.error {|
File "_", line 1, characters 13-15:
Error: ## is not a valid value identifier.
|}]


