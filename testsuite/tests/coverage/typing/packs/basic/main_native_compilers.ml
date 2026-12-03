(* TEST
 (* main.ml, with the native-code compilers, which record the coverage of
    the type checker. *)
 readonly_files = "main.ml member.ml";
 {
   setup-ocamlc.opt-build-env;
   flags = "-for-pack Pack";
   module = "member.ml";
   ocamlc.opt;
   module = "";
   flags = "-pack";
   program = "pack.cmo";
   all_modules = "member.cmo";
   ocamlc.opt;
   flags = "";
   module = "main.ml";
   ocamlc.opt;
   module = "";
   program = "${test_build_directory}/main.byte";
   all_modules = "pack.cmo main.cmo";
   ocamlc.opt;
   exit_status = "0";
   run;
   check-program-output;
 }{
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
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/packs/basic/main_native_compilers.ml.
   Copies of main.ml, member.ml from testsuite/tests/packs/basic. *)

let say_hello () =
  Pack.Member.say_hello ()

let () =
  say_hello ();

  let ctor = Obj.Extension_constructor.of_val Pack.Member.A in
  print_endline (Obj.Extension_constructor.name ctor)

