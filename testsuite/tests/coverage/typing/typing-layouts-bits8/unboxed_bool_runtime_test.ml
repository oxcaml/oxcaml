(* TEST
 flags = "-Oclassic -O3";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-bits8/unboxed_bool_runtime_test.ml: the
   items of it that reach code in typing/ that no other coverage test reaches,
   compiled with ocamlopt.opt. *)

external c_not : (bool#[@unsafe_unextended]) -> bool# = "not_bytecode" "not"
