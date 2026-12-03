(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-warnings/untagged_external_small_int_return.ml
   (expect test): an item of it that reaches code that no other test in stage 1
   reaches, compiled with ocamlopt.opt, as oxpect can't run it: linking it needs
   C functions that the test doesn't provide. *)

(* Tests of Warning 182 (untagged-external-small-int-return *)
external foo : int -> (int8 [@untagged]) = "" "foo"
