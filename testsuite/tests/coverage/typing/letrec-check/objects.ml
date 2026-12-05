(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-check/objects.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let rec x = y#m and y = object method m = () end
[%%expect.error {|
File "_", line 1, characters 12-15:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

let rec x = object val mutable v = 0 method m = v <- y end and y = 1
[%%expect.error {|
File "_", line 1, characters 12-58:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

