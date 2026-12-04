(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/float_block_gc.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, converted
   to oxpect. *)

type r = { a : float; b : float; c : float; d : float; e : float; f : float;
           g : float; h : float; i : float; j : float; k : float; l : float }

let churn x =
  let a = Array.make 64 x in
  float_of_int (Array.length a) +. 0.5

let mk () =
  let rec r = { a = churn 1; b = churn 2; c = churn 3; d = churn 4;
                e = churn 5; f = churn 6; g = churn 7; h = churn 8;
                i = churn 9; j = churn 10; k = churn 11; l = churn 12 }
  and get () = r.a in
  get
