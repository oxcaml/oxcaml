(* TEST
 readonly_files = "probe_names_user.ml";
 flags = "-stop-after typing";
 setup-ocamlc.opt-build-env;
 module = "probe_names_user.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/probe_names.ml. *)

(* [%probe_is_enabled] can only name a probe of the same compilation unit. *)
