(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/extra_argument_to_unbound_function.ml. *)

(* The function is unbound, so its type is unknown: the extra argument
   doesn't trigger warning 20 (ignored-extra-argument), only the unbound
   value error is reported. *)
let _ = (unbound 1) 2
