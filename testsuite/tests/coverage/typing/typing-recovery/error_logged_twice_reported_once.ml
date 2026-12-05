(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/error_logged_twice_reported_once.ml. *)

(* Recovery logs the error below twice; errors at the same location are
   reported once. *)
let rec f : int = fun x -> x
