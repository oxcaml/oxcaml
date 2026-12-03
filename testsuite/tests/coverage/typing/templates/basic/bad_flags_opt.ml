(* TEST
 readonly_files = "\
   arg_of_missing_param.ml arg_of_missing_param.reference \
   arg_of_non_param.ml arg_of_non_param.reference \
   bad_impl_as_param.ml bad_impl_as_param.reference \
   bad_param_impl.ml bad_param_impl.mli bad_param_impl.reference \
   bad_param_packed.mli bad_param_packed.reference \
   inconsistent_arg.ml inconsistent_arg.mli inconsistent_arg.reference \
   monoid.mli \
   uncompiled_intf.ml uncompiled_intf.mli uncompiled_intf.reference \
   widget.mli \
 ";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 flags = "-as-parameter";
 module = "monoid.mli";
 ocamlopt.opt;
 flags = "";
 module = "widget.mli";
 ocamlopt.opt;
 {
   flags = "-as-parameter";
   module = "bad_impl_as_param.ml";
   compiler_output2 = "bad_impl_as_param.output";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   compiler_reference2 = "bad_impl_as_param.reference";
   check-ocamlopt.opt-output;
 }{
   flags = "-as-parameter";
   module = "bad_param_impl.mli";
   ocamlopt.opt;
   {
     flags = "";
     module = "bad_param_impl.ml";
     compiler_output2 = "bad_param_impl.output";
     ocamlopt_opt_exit_status = "2";
     ocamlopt.opt;
     compiler_reference2 = "bad_param_impl.reference";
     check-ocamlopt.opt-output;
   }
 }{
   flags = "-as-parameter -for-pack Pack";
   module = "bad_param_packed.mli";
   compiler_output2 = "bad_param_packed.output";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   compiler_reference2 = "bad_param_packed.reference";
   check-ocamlopt.opt-output;
 }{
   flags = "-as-argument-for Widget";
   module = "arg_of_non_param.ml";
   compiler_output2 = "arg_of_non_param.output";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   compiler_reference2 = "arg_of_non_param.reference";
   check-ocamlopt.opt-output;
 }{
   flags = "-as-argument-for Missing_param";
   module = "arg_of_missing_param.ml";
   compiler_output2 = "arg_of_missing_param.output";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   compiler_reference2 = "arg_of_missing_param.reference";
   check-ocamlopt.opt-output;
 }{
   flags = "";
   module = "inconsistent_arg.mli";
   ocamlopt.opt;
   {
     flags = "-as-argument-for Monoid";
     module = "inconsistent_arg.ml";
     compiler_output2 = "inconsistent_arg.output";
     ocamlopt_opt_exit_status = "2";
     ocamlopt.opt;
     compiler_reference2 = "inconsistent_arg.reference";
     check-ocamlopt.opt-output;
   }
 }{
   flags = "";
   module = "uncompiled_intf.ml";
   compiler_output2 = "uncompiled_intf.output";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   compiler_reference2 = "uncompiled_intf.reference";
   check-ocamlopt.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/basic/bad_flags_opt.ml.
   Copies of bad_impl_as_param.ml, bad_impl_as_param.reference, bad_param_impl.ml, bad_param_impl.mli, bad_param_impl.reference, bad_param_packed.mli, bad_param_packed.reference, monoid.mli, widget.mli from testsuite/tests/templates/basic. *)

(* Errors in the use of -as-parameter and -as-argument-for, and of compiled
   interfaces, from ocamlopt.opt.
   CR-someday: the errors about -for-pack and -as-argument-for are reported
   at "_none_" rather than at the file being compiled. *)
