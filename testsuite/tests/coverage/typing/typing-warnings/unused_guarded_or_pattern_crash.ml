(* TEST
 ocamlrunparam = "b=0";
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/unused_guarded_or_pattern.ml, an expect test. *)

(* From unused_guarded_or_pattern.ml (see there): the compiler fails, which oxpect can't record as it compiles the test as one file. *)

let f x =
  match x with
  | (_, _) -> 0
  | ((Some y, None) | (None, Some y)) when y > 0 -> y
