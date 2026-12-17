(* TEST
 readonly_files = "sink.mli sink.ml copy.ml ascii.txt smile.txt party.txt";
 setup-ocamlc.byte-build-env;
 program = "${test_build_directory}/copy.exe";
 all_modules = "sink.mli sink.ml copy.ml";
 ocamlc.byte;
 {
   arguments = "ascii.txt";
   output = "ascii.output";
   reference = "${test_source_directory}/ascii.reference";
   run;
   check-program-output;
 }{
   arguments = "smile.txt";
   output = "smile.output";
   reference = "${test_source_directory}/smile.reference";
   run;
   check-program-output;
 }{
   arguments = "party.txt";
   output = "party.output";
   reference = "${test_source_directory}/party.reference";
   run;
   check-program-output;
 }
*)
