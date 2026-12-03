(* TEST
 readonly_files = "main.ml member.ml";
 reference = "${test_source_directory}/main.reference";
 setup-ocamlopt.opt-build-env;
 flags = "-for-pack Pack";
 module = "member.ml";
 ocamlopt.opt;
 module = "";
 flags = "-pack";
 program = "pack.cmx";
 all_modules = "member.cmx";
 ocamlopt.opt;
 flags = "";
 module = "main.ml";
 ocamlopt.opt;
 module = "";
 program = "${test_build_directory}/main.exe";
 all_modules = "pack.cmx main.cmx";
 ocamlopt.opt;
 exit_status = "0";
 run;
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/basic/pack_native.ml.
   Copies of main.ml, member.ml from testsuite/tests/packs/basic. *)

(* The same pack as in [main.ml], built by ocamlopt.opt. *)
