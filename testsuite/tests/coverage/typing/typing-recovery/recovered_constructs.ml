(* TEST
   flags = " -typing-recovery -syntax-quotations";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/recovered_constructs.ml. *)

(* With typing recovery, typing goes on after these errors, so that later
   errors are reported too. *)

(* A splice without the runtime_metaprogramming extension, in an argument. *)
let f x = ignore ($x)

(* An error in the left-hand side of a sequence: as there were errors, the
   statement is not checked to be a total application. *)
let s = (1 + "a"); ()
