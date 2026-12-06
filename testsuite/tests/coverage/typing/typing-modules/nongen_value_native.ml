(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/nongen_value_native.ml. *)

(* The type of a value of a compilation unit must not contain
   non-generalizable type variables. *)
let r = ref ([], [])
