(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/labels.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, converted to
   oxpect. *)

let f () ~x = x ()
let rec x = f ~x
