(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-core-bugs/missing_rec_hint.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let facto n =   (* missing [rec] *)
   if n = 0 then 1 else n * facto (n-1)
[%%expect.error {|
File "_", line 1, characters 28-33:
Error: Unbound value facto
Hint: If this is a recursive definition,
you should add the rec keyword on line 0
|}]

;;

