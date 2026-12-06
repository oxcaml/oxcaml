(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/pr8681.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, converted to
   oxpect. *)

let rec foo =
  let rec f = function
    | 0 -> 100
    | n -> foo (n-1)
  and g = function
    | 0 -> 200
    | n -> f (n-1) in
  g
