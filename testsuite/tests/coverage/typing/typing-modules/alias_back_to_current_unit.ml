(* TEST
 readonly_files = "abcu_alias.mli abcu_user.ml";
 setup-ocamlc.opt-build-env;
 flags = "-no-alias-deps";
 module = "abcu_alias.mli";
 ocamlc.opt;
 flags = "";
 module = "abcu_user.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/alias_back_to_current_unit.ml. *)

(* A compilation unit can't use an alias, from another unit, for itself. *)
