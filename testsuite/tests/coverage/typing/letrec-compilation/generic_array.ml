(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/generic_array.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, converted
   to oxpect. *)

let rec x = let _y = [| |] in ();;
