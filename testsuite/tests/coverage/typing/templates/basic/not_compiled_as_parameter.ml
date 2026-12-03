(* TEST
 readonly_files = "\
   ncp_not_param.mli ncp_user.ml ncp_alias.ml \
   ncp_param.mli ncp_arg.ml ncp_instance.ml \
   not_compiled_as_parameter.user.reference \
   not_compiled_as_parameter.alias.reference \
   not_compiled_as_parameter.instance.reference \
 ";
 setup-ocamlc.opt-build-env;
 module = "ncp_not_param.mli";
 ocamlc.opt;
 flags = "-parameter Ncp_not_param";
 module = "ncp_user.ml";
 compiler_output2 = "not_compiled_as_parameter.user.output";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference2 = "not_compiled_as_parameter.user.reference";
 check-ocamlc.opt-output;
 flags = "-parameter Ncp_not_param -no-alias-deps";
 module = "ncp_alias.ml";
 compiler_output2 = "not_compiled_as_parameter.alias.output";
 ocamlc.opt;
 compiler_reference2 = "not_compiled_as_parameter.alias.reference";
 check-ocamlc.opt-output;
 flags = "-as-parameter";
 module = "ncp_param.mli";
 ocamlc_opt_exit_status = "0";
 ocamlc.opt;
 flags = "-as-argument-for Ncp_param";
 module = "ncp_arg.ml";
 ocamlc.opt;
 flags = "-w -misplaced-attribute";
 module = "ncp_instance.ml";
 compiler_output2 = "not_compiled_as_parameter.instance.output";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference2 = "not_compiled_as_parameter.instance.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/basic/not_compiled_as_parameter.ml. *)

(* A module can only be declared as a parameter of the current unit
   ([-parameter]) if it was compiled as one ([-as-parameter]), and only
   modules that take parameters can be instantiated.

   CR-someday: the first two errors say that the module is a parameter that
   isn't declared as one, which is the error for the opposite mistake. *)
