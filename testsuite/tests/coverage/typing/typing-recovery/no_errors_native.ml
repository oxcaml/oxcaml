(* TEST
 flags = " -typing-recovery";
 readonly_files = "no_errors_native.mli";
 setup-ocamlopt.opt-build-env;
 all_modules = "no_errors_native.mli no_errors_native.ml";
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/no_errors_native.ml. *)

(* Typing recovery doesn't change the typing of correct units. *)
let x = 1
