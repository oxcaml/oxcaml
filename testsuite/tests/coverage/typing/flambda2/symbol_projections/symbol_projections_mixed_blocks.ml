(* TEST
 readonly_files = "symbol_projections_mixed_blocks_dep.ml";
 setup-ocamlopt.opt-build-env;
 module = "symbol_projections_mixed_blocks_dep.ml";
 ocamlopt.opt;
 module = "symbol_projections_mixed_blocks.ml";
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From
   testsuite/tests/flambda2/symbol_projections/symbol_projections_mixed_blocks.ml:
   the items of it that reach code in typing/ that no other coverage test
   reaches, compiled with ocamlopt.opt. *)

[@@@ocaml.flambda_o3]
