(* TEST
 readonly_files = "cu_self_alias.ml";
 setup-ocamlc.opt-build-env;
 module = "cu_self_alias.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/alias_to_current_unit.ml. *)

(* A compilation unit can't refer to itself, even through an alias. *)
