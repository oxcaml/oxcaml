(* TEST
 codegen_variant = "base";
 variant_available;
 shared-libraries;
 setup-ocamlopt.byte-build-env;
 flags = "-shared";
 all_modules = "codegen_fingerprint.ml";
 program = "codegen_fingerprint.cmxs";
 ocamlopt.byte;
 check-ocamlopt.byte-output;
 program = "-no-code -no-approx codegen_fingerprint.cmx";
 ocamlobjinfo_codegen_fingerprint = "true";
 ocamlobjinfo;
 program = "codegen_fingerprint.cmxs";
 ocamlobjinfo;
 check-program-output;
*)

(* Checks that ocamlobjinfo prints the codegen fingerprint recorded in
   native artifacts: that of a .cmx file, and that of a unit of a plugin.
   The reference shows every axis, so the test names
   its variant, and runs wherever the compiler under test has that
   variant.  The ocamlobjinfo action only keeps that line where a test
   asks for it, as this one does: question.ml, which does not, covers the
   rest of the output for every variant. *)
let answer () = 42
