(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/nested.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, converted to
   oxpect. *)

(* Mantis PR7447 *)

let rec r = (let rec x = `A r and y = fun () -> x in y)

let (`A x) = r ()
