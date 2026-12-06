(* TEST
 readonly_files = "occur_hidden.ml occur_user.ml";
 setup-ocamlc.opt-build-env;
 module = "occur_hidden.ml";
 ocamlc.opt;
 module = "occur_user.ml";
 ocamlc.opt;
 script = "rm -f occur_hidden.cmi";
 script;
 module = "occur_check_missing_type.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference = "${test_source_directory}/occur_check_missing_type.compilers.reference";
 check-ocamlc.opt-output;
*)

(* Not from an existing test: written for the occur check on a type
   constructor whose declaration is missing. [Occur_user.u] is
   [Occur_hidden.t], and the cmi of [Occur_hidden] is missing, so the occur
   check looks inside the arguments of [Occur_hidden.t] without knowing its
   variance. *)
let f (x : 'a Occur_user.u) = (x : 'a)
