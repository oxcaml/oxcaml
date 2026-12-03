(* TEST
 readonly_files = "member.ml";
 setup-ocamlopt.opt-build-env;
 flags = "-for-pack Pack";
 module = "member.ml";
 ocamlopt.opt;
 flags = "-for-pack Other";
 module = "wrong_package.ml";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/inconsistent/wrong_package.ml.
   Copies of member.ml from testsuite/tests/packs/inconsistent. *)

(* A member of one package can't refer to a member of another. *)

(* CR-someday: the error message ends with a stray "]" (a missing "@" in
   its format string in [Persistent_env.report_error_doc]). *)

module _ = Member
