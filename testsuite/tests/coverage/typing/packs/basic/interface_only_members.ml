(* TEST
 readonly_files = "\
   no_code.mli code_value.mli code_exception.mli code_class.mli \
   code_value.reference code_exception.reference code_class.reference \
   code_functor.reference code_module.reference \
   code_functor.mli code_module.mli strengthened_base.mli code_strengthened.mli code_strengthened.reference \
 ";
 setup-ocamlc.opt-build-env;
 flags = "-for-pack Pack";
 module = "no_code.mli";
 ocamlc.opt;
 module = "code_value.mli";
 ocamlc.opt;
 module = "code_exception.mli";
 ocamlc.opt;
 module = "code_class.mli";
 ocamlc.opt;
 module = "code_functor.mli";
 ocamlc.opt;
 module = "code_module.mli";
 ocamlc.opt;
 flags = "-extension module_strengthening";
 module = "strengthened_base.mli";
 ocamlc.opt;
 flags = "-extension module_strengthening -for-pack Pack";
 module = "code_strengthened.mli";
 ocamlc.opt;
 flags = "-pack";
 module = "";
 {
   program = "pack.cmo";
   all_modules = "no_code.cmi";
   ocamlc.opt;
 }{
   program = "pack.cmo";
   all_modules = "code_value.cmi";
   compiler_output2 = "code_value.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "code_value.reference";
   check-ocamlc.opt-output;
 }{
   program = "pack.cmo";
   all_modules = "code_exception.cmi";
   compiler_output2 = "code_exception.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "code_exception.reference";
   check-ocamlc.opt-output;
 }{
   program = "pack.cmo";
   all_modules = "code_class.cmi";
   compiler_output2 = "code_class.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "code_class.reference";
   check-ocamlc.opt-output;
 }{
   program = "pack.cmo";
   all_modules = "code_functor.cmi";
   compiler_output2 = "code_functor.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "code_functor.reference";
   check-ocamlc.opt-output;
 }{
   program = "pack.cmo";
   all_modules = "code_module.cmi";
   compiler_output2 = "code_module.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "code_module.reference";
   check-ocamlc.opt-output;
 }{
   program = "pack.cmo";
   all_modules = "code_strengthened.cmi";
   compiler_output2 = "code_strengthened.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "code_strengthened.reference";
   check-ocamlc.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/basic/interface_only_members.ml. *)

(* A pack can include a member that only has an interface if the interface
   needs no code: it has types, module types, class types, primitives, and
   submodules that need no code, or aliases. Values, exceptions, classes,
   functors and modules of a named or strengthened module type need
   code. *)
