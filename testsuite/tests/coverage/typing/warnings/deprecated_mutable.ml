(* TEST
 flags = "-w +A-70";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/warnings/deprecated_mutable.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, compiled with
   ocamlopt.opt. *)

type t = {mutable x : int [@deprecated_mutable]}
