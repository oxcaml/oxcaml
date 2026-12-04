(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/ref.ml: the items of it that reach
   code in typing/ that no other coverage test reaches, converted to oxpect.
   *)

type t = { mutable next : t; mutable inst : n ref }
and n = T of t

let f t1 t2 =
  let rec self = ref init
  and init () = t1 (function () -> self := t2; t2 ())
  in fun () -> !self ()
