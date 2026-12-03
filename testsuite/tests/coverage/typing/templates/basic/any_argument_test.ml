(* TEST

 readonly_files = "\
   unrepresentable_param.mli \
   any_argument.mli any_argument.reference \
   included_argument.ml \
   included_argument_intf.mli \
   included_any_argument_intf.mli included_any_argument_intf.reference \
 ";

 setup-ocamlopt.opt-build-env;

 flags = "-as-parameter";
 module = "unrepresentable_param.mli";
 ocamlopt.opt;

 flags = "-as-argument-for Unrepresentable_param";
 module = "any_argument.mli";
 compiler_output2 = "any_argument.output";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;

 compiler_reference2 = "any_argument.reference";
 check-ocamlopt.opt-output;

 module = "included_argument.ml";
 compiler_output2 = "included_argument.output";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;

 module = "included_argument_intf.mli";
 compiler_output2 = "included_argument_intf.output";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;

 module = "included_any_argument_intf.mli";
 compiler_output2 = "included_any_argument_intf.output";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;

 compiler_reference2 = "included_any_argument_intf.reference";
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/templates/basic/any_argument_test.ml, compiled with
   the native compiler rather than the bytecode one, so that the compiler
   records its coverage. Copies of any_argument.mli, any_argument.reference,
   included_any_argument_intf.mli, included_any_argument_intf.reference,
   included_argument.ml, included_argument_intf.mli, unrepresentable_param.mli
   from there. *)
