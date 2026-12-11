(* TEST
(* This tests what a unit compiled with -persistent-deps, which leaves the
   imports of Y to be checked (see pending.ml), is like once it is to be
   loaded dynamically.

   Dynlink cannot check them, so it refuses a bytecode object or a shared
   library that leaves them pending. A shared library linked without
   -persistent-deps has them checked then, and lists them: the host, linked
   with another version of Z, refuses it. *)

 include dynlink;
 libraries = "";
 subdirectories = "libx liby libz libz_alt manifests";
 set MANIFEST_FILES_ROOT = ".";
 shared-libraries;
 {
   setup-ocamlc.byte-build-env;
   flags = "-I libz -nocwd";
   module = "libz/z.ml";
   ocamlc.byte;
   flags = "-I libz -I liby -nocwd";
   module = "liby/y.mli";
   ocamlc.byte;
   flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
   module = "libx/x.ml";
   ocamlc.byte;
   flags = "";
   module = "pending_dynlink.ml";
   ocamlc.byte;
   program = "./pending_dynlink.byte.exe";
   libraries = "dynlink";
   all_modules = "pending_dynlink.cmo";
   module = "";
   ocamlc.byte;
   arguments = "libx/x.cmo";
   run;
   reference = "${test_source_directory}/pending_dynlink.pending.reference";
   check-program-output;
 }{
   native-dynlink;
   setup-ocamlopt.byte-build-env;
   flags = "-I libz -nocwd";
   module = "libz/z.ml";
   ocamlopt.byte;
   flags = "-I libz_alt -nocwd";
   module = "libz_alt/z.ml";
   ocamlopt.byte;
   flags = "-I libz -I liby -nocwd";
   module = "liby/y.mli";
   ocamlopt.byte;
   flags = "-persistent-deps -I-manifest manifests/liby.txt -I libx -nocwd";
   module = "libx/x.ml";
   ocamlopt.byte;
   flags = "-shared -persistent-deps";
   program = "libx/x_pending.cmxs";
   all_modules = "libx/x.cmx";
   module = "";
   ocamlopt.byte;
   flags = "-shared -use-persistent-deps";
   program = "libx/x.cmxs";
   ocamlopt.byte;
   flags = "";
   module = "pending_dynlink.ml";
   ocamlopt.byte;
   flags = "-linkall";
   program = "./pending_dynlink.exe";
   libraries = "dynlink";
   all_modules = "libz_alt/z.cmx pending_dynlink.cmx";
   module = "";
   ocamlopt.byte;
   arguments = "libx/x_pending.cmxs";
   output = "pending.output";
   run;
   reference = "${test_source_directory}/pending_dynlink.pending.reference";
   check-program-output;
   arguments = "libx/x.cmxs";
   output = "resolved.output";
   run;
   reference = "${test_source_directory}/pending_dynlink.resolved.reference";
   check-program-output;
 }
*)

let () =
  match Dynlink.loadfile Sys.argv.(1) with
  | () -> print_endline "loaded"
  | exception Dynlink.Error error ->
    print_endline (Dynlink.error_message error)
