(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/typedecl_errors.ml, an expect test. *)

(* From typedecl_errors.ml (see there): the error has no location in an item, so oxpect can't record it. *)

type t = { x : int; x : int }
