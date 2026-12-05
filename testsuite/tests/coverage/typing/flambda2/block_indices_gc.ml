(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/flambda2/block_indices_gc.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, compiled with
   ocamlopt.opt. *)

external get64 : 'a -> int64_u -> int64_u = "%get_idx"
