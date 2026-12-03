(* TEST
 readonly_files = "\
   ig_p.mli ig_m.ml ig_a.ml ig_user.ml \
   inconsistent_global_bindings.checked.reference \
   inconsistent_global_bindings.no-alias-deps.reference \
 ";
 setup-ocamlc.opt-build-env;
 flags = "-as-parameter";
 module = "ig_p.mli";
 ocamlc.opt;
 flags = "-parameter Ig_p";
 module = "ig_m.ml ig_a.ml";
 ocamlc.opt;
 flags = "";
 module = "ig_m.ml";
 ocamlc.opt;
 {
   flags = "-parameter Ig_p";
   module = "ig_user.ml";
   compiler_output2 = "inconsistent_global_bindings.checked.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "inconsistent_global_bindings.checked.reference";
   check-ocamlc.opt-output;
 }{
   set OCAMLRUNPARAM = "b=0";
   flags = "-parameter Ig_p -no-alias-deps";
   module = "ig_user.ml";
   compiler_output2 = "inconsistent_global_bindings.no-alias-deps.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "inconsistent_global_bindings.no-alias-deps.reference";
   check-ocamlc.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/basic/inconsistent_global_bindings.ml. *)

(* [ig_a.cmi] was compiled when [Ig_m] took the parameter [Ig_p], and
   [ig_m.cmi] has been recompiled since without it, so the two interfaces
   disagree about what [Ig_m] is.

   CR-someday: with [-no-alias-deps], the aliases' interfaces are only
   loaded to check that they exist (for warning 49 [no-cmi-file]), without
   checking their consistency, and the disagreement is a fatal error rather
   than the error about inconsistent assumptions. *)
