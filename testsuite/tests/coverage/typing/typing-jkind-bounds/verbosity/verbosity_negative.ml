(* TEST
 ocamlrunparam = "b=0";
 flags = "-kind-verbosity -1 -i";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/verbosity/verbosity_negative.ml, an expect test. *)

(* Compiled with ocamlopt.opt rather than oxpect: printing a kind fails, which oxpect can't record as it compiles the test as one file. *)

(* Kind verbosity levels are non-negative. *)

(* Adapted: main's error for a layout mismatch doesn't print the kinds with
   their mod bounds, so the program has a mismatch of mod bounds instead. *)
type s : immutable_data = int ref
(* CR-someday lwhite: a negative level should be rejected when the command
   line is parsed, rather than raise an exception when a kind is printed. *)
