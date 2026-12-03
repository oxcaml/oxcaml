(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/failed_local_open_hides_body_errors.ml. *)

(* Once the open fails, errors in its body (here, the unbound [x]) could be
   caused by the missing module, so they are not reported. *)
let a = let open Unbound in x + 1
