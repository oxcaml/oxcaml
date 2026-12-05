(* TEST
 (* main.ml, with ocamlopt.opt, whose coverage of the type checker is
    recorded. *)
 readonly_files = "member.ml use_member_directly.ml";
 setup-ocamlopt.opt-build-env;
 flags = "-for-pack Pack";
 module = "member.ml";
 ocamlopt.opt;
 script = "mkdir subdir/";
 script;
 script = "cp use_member_directly.ml member.ml subdir/";
 script;
 cwd = "subdir";
 cd;
 flags = "";
 module = "member.ml";
 ocamlopt.opt;
 module = "use_member_directly.ml";
 ocamlopt.opt;
 cwd = "..";
 cd;
 flags = "-for-pack Pack -I subdir";
 module = "main_ocamlopt_opt.ml";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/inconsistent/main_ocamlopt_opt.ml.
   Copies of member.ml, use_member_directly.ml from testsuite/tests/packs/inconsistent. *)

module _ = Member
module _ = Use_member_directly
