(* TEST
 setup-ocamlopt.byte-build-env;
 compile_only = "true";
 ocamlopt.byte;
 program = "-no-code -no-approx ocamlobjinfo_fingerprint.cmx";
 script = "grep -c ^Codegen ${output}";
 stdout = "grep.output";
 stderr = "grep.output";
 {
   output = "default.output";
   ocamlobjinfo;
   exit_status = "1";
   script;
 }{
   output = "kept.output";
   ocamlobjinfo_codegen_fingerprint = "true";
   ocamlobjinfo;
   script;
 }
*)

(* The ocamlobjinfo action leaves the line of the codegen fingerprint of a
   native file out of its output, and keeps it for a test that sets
   ocamlobjinfo_codegen_fingerprint: grep finds no such line in the first
   block and one in the second, whatever variant the test runs under. *)

let answer () = 42
