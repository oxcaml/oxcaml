(* TEST
 readonly_files = "perturb.ml unbox.ml check_names.sh";
 flambda2;
 setup-ocamlopt.byte-build-env;
 compile_only = "true";
 all_modules = "perturb.ml";
 ocamlopt.byte;
 flags = "-O3 -open Perturb";
 all_modules = "unbox.ml";
 ocamlopt.byte;
 check-ocamlopt.byte-output;
 stdout = "scripts.output";
 stderr = "scripts.output";
 script = "sh check_names.sh";
 script;
*)

(* The names of the variables that the middle end creates for the components
   of a mutable variable are derived from the variable's name, not from its
   stamp, so they don't depend on how many identifiers were created before
   (here, by [-open Perturb]). This file is just the test driver. *)
