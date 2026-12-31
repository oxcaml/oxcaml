(* TEST
 readonly_files = "compared-outputs.sh";
 file = "${ocamlsrcdir}/ocamltest/ocamltest";
 file-exists;
 setup-simple-build-env;
 output = "${test_build_directory}/compared_outputs.output";
 script = "sh compared-outputs.sh";
 script;
 check-program-output;
*)

(* The dune rules that run tests on the boot compiler leave it to dune to
   compare an output with its reference: ocamltest keeps a copy of the output
   under a name that the rule repeats. The rule is written in one place and
   the test runs in another, so the name must not depend on the place, also
   when the reference is in a subdirectory of the test's directory. *)
