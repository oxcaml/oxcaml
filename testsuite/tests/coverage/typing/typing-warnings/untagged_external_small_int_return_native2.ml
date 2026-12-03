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

(* Warning is not issued for [[@unboxed]] *)
external foo : int -> (int8 [@unboxed]) = "" "foo"
external foo : int -> (int16 [@unboxed]) = "" "foo"
