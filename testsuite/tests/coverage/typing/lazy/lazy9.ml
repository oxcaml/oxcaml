(* TEST
 oxpect;
*)

(* From testsuite/tests/lazy/lazy9.ml: the items of it that reach code in
   typing/ that no other coverage test reaches, converted to oxpect. *)

(* *)
let todo () : float =
  let rec l =
    let x = lazy (Lazy.force (Lazy.force l)) in
    lazy x
  in
  Lazy.force (Lazy.force l)
