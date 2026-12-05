(* TEST
 readonly_files = "env_errors_source.mli env_errors_main.ml";
 setup-ocamlc.opt-build-env;
 module = "env_errors_source.mli";
 ocamlc.opt;
 script = "cp env_errors_source.cmi env_errors_renamed.cmi";
 script;
 flags = "-typing-recovery";
 module = "env_errors_main.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/env_errors.ml. *)

(* With typing recovery, errors from the environment, such as unbound
   names, are recovered from, but errors loading compiled interfaces are
   not. *)
