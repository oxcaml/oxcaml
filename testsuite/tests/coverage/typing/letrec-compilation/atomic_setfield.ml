(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/letrec-compilation/atomic_setfield.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, compiled
   with ocamlopt.opt. *)

type t = { mutable x : int [@atomic] }

let t = { x = 1 }

let rec r = (t.x <- 2)
