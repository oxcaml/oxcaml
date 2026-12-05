(* TEST
 readonly_files = "code_present_alias.mli code_present_alias.reference";
 setup-ocamlc.opt-build-env;
 flags = "-extension module_strengthening -for-pack Pack";
 module = "code_present_alias.mli";
 ocamlc.opt;
 flags = "-pack";
 module = "";
 program = "pack.cmo";
 all_modules = "code_present_alias.cmi";
 compiler_output2 = "code_present_alias.output";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference2 = "code_present_alias.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/basic/interface_only_present_alias.ml. *)

(* A pack member that only has an interface needs code if it has a module
   whose submodule is a present alias: here [N.A], an alias to [X.A] made
   by strengthening [N]'s signature with [X], where [X] itself needs no
   code. *)
