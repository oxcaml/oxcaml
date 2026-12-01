(* TEST
 lib = "plugin_generic_functions_lib";
 readonly_files = "${lib}.ml";
 symbols = "sh ${test_source_directory}/link_guard.sh generic-functions";
 shared-libraries;
 native-dynlink;
 setup-ocamlopt.byte-build-env;
 all_modules = "${lib}.ml";
 flags = "-a";
 program = "${lib}.cmxa";
 ocamlopt.byte;
 all_modules = "${lib}.cmxa";
 flags = "-shared -linkall";
 program = "whole.cmxs";
 ocamlopt.byte;
 flags = "-shared";
 program = "empty.cmxs";
 ocamlopt.byte;
 script = "${symbols} whole.cmxs empty.cmxs";
 output = "symbols.output";
 script;
 check-program-output;
*)

(* A plugin made from an archive alone, of which the link takes no unit, as
   here (no -linkall, and no other file to need one), has nothing in it that
   tells Dynlink which codegen variant it was built for, and Dynlink loads
   it. The generic functions that the units of the archive need are
   compiled into the plugin that contains those units, and not into this
   one: a plugin exports its generic functions, and the plugins loaded
   after this one would take them from it, whatever variant it was built
   for. *)

let () = print_endline "not run"
