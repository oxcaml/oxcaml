(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-simd/test_enabled.ml (expect test): an item of it
   that reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: linking it needs C functions that the
   test doesn't provide. *)

(* [@unboxed] is supported on [mask]. *)
external id : (mask[@unboxed]) -> (mask[@unboxed]) = "id_byte" "id_native";;
;;
