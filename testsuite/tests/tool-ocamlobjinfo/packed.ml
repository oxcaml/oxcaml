(* TEST
 setup-ocamlopt.byte-build-env;
 flags = "-for-pack Pack";
 module = "packed.ml";
 ocamlopt.byte;
 module = "";
 flags = "-pack";
 program = "pack.cmx";
 all_modules = "packed.cmx";
 ocamlopt.byte;
 check-ocamlopt.byte-output;
 {
   program = "-no-code -no-approx pack.cmx";
   ocamlobjinfo;

   (* The codegen fingerprint depends on the configure flags; strip it so
      the reference holds on all configurations. *)
   stdout = "strip-codegen-fingerprint.stdout";
   stderr = "strip-codegen-fingerprint.stderr";
   script = "sh ${test_source_directory}/strip-codegen-fingerprint.sh ${output}";
   script;

   check-program-output;
 }{
   program = "pack.cmx";
   ocamlobjinfo;
   (* As in question.ml, the full output varies too much to check. *)
 }
*)

(* The static data of a packed .cmx must be in the section that the .cmx
   records for it: [ocamlobjinfo] used to crash reading it. [answer] is a
   function so that the pack also has a code section. *)
let answer () = 42
