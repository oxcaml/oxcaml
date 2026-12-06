(* TEST_BELOW
(* Blank lines added here to preserve locations. *)



*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/typing_recovery_errors.ml. *)

(* With [-typing-recovery], type errors are recorded and typing goes on, so
   that every error of a file is reported; the recorded errors keep copies of
   the types they mention. *)

let f (x : int) = (x : string)

let g (x : int) = (x :> string)

(* TEST
 flags = "-typing-recovery";
 setup-ocamlc.opt-build-env;
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)
