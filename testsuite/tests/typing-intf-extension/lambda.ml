(* TEST
 readonly_files = "no_code.mli no_code.ml lambda.reference";
 setup-ocamlc.byte-build-env;
 module = "no_code.mli";
 ocamlc.byte;
 flags = "-dlambda -dno-unique-ids";
 module = "no_code.ml";
 compiler_output = "lambda.output";
 ocamlc.byte;
 compiler_reference = "lambda.reference";
 check-ocamlc.byte-output;
*)

(* [include [%intf]] and [module I = [%intf]] of an interface without
   submodules compile to no code beyond an empty block for [I]. *)
