(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/errors_in_two_files.ml. *)

(* A line directive moves the last error to another file: all three errors
   are reported, in source order. *)
let a : string = 1
let b : string = 2
# 1 "other_file.ml"
let c : string = 3
