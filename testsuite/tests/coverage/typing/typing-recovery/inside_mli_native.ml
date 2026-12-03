(* TEST
 readonly_files = "inside_mli.mli";
 flags = " -typing-recovery";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 all_modules = "inside_mli.mli";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/inside_mli_native.ml.
   Copies of inside_mli.mli from testsuite/tests/typing-recovery. *)

(* The errors in an interface are recovered from by ocamlopt.opt too, as in
   [inside_mli.ml]. *)
