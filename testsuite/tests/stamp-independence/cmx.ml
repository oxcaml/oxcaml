(* TEST
 readonly_files = "perturb.ml unbox.ml check_names.sh";
 flambda2;
 setup-ocamlopt.byte-build-env;
 compile_only = "true";
 all_modules = "perturb.ml";
 ocamlopt.byte;
 flags = "-O3 -open Perturb -drawflambda -dno-canonical-ids";
 all_modules = "unbox.ml";
 compiler_output = "unbox.dump";
 ocamlopt.byte;
 stdout = "scripts.output";
 stderr = "scripts.output";
 script = "sh check_names.sh";
 script;
*)

(* The names of the variables that the middle end creates for the components
   of a mutable variable are derived from the variable's name, not from its
   stamp, so they don't depend on how many identifiers were created before
   (here, by [-open Perturb]).

   The names are looked for in the Flambda dump, which has the function's
   body even under [-Oclassic] (unlike the [.cmx]), and both the dump and the
   [.cmx] are checked for stamped names. ocamltest passes [-dcanonical-ids]
   by default, which would hide the stamps, so it is disabled. This file is
   just the test driver. *)
