(* TEST
(* The CRC of a .cmx (its "CRC of implementation") is not a digest of its
   import tables, like the CRC of a .cmi.

   1. M reads P's interface. Recompiling M after P's interface changed
      changes M's import table, but not M's CRC, since nothing else in
      m.cmx changed.
   2. The tables are still checked when linking: a stale M (compiled
      against the old P) linked with Q (compiled against the new P) is
      rejected, and so is a stale X (compiled against an older
      implementation of Y) linked with the new Y. *)

 subdirectories = "v1 v2";
 readonly_files = "m.ml q.ml x.ml y_v1.ml y_v2.ml";
 native-compiler;
 setup-ocamlopt.byte-build-env;
 compile_only = "true";

 module = "v1/p.mli";
 ocamlopt.byte;
 module = "v2/p.mli";
 ocamlopt.byte;

 flags = "-I v1 -w -58";
 module = "m.ml";
 ocamlopt.byte;
 script = "mkdir old";
 script;
 src = "m.cmx m.cmi m.o";
 dst = "old/";
 copy;

 flags = "-I v2 -w -58";
 module = "m.ml";
 ocamlopt.byte;
 module = "q.ml";
 ocamlopt.byte;

 script = "sh ${test_source_directory}/same_crc.sh old/m.cmx m.cmx";
 script;

 flags = "";
 src = "y_v1.ml";
 dst = "y.ml";
 copy;
 module = "y.ml";
 ocamlopt.byte;
 module = "x.ml";
 ocamlopt.byte;
 src = "y_v2.ml";
 dst = "y.ml";
 copy;
 module = "y.ml";
 ocamlopt.byte;
 {
   compile_only = "false";
   module = "";
   flags = "-I old";
   all_modules = "old/m.cmx q.cmx";
   program = "${test_build_directory}/stale_intf.exe";
   ocamlopt_byte_exit_status = "2";
   compiler_output = "stale_intf.output";
   ocamlopt.byte;
   compiler_reference = "${test_source_directory}/stale_intf.reference";
   check-ocamlopt.byte-output;
 }{
   compile_only = "false";
   module = "";
   all_modules = "x.cmx y.cmx";
   program = "${test_build_directory}/stale_impl.exe";
   ocamlopt_byte_exit_status = "2";
   compiler_output = "stale_impl.output";
   ocamlopt.byte;
   compiler_reference = "${test_source_directory}/stale_impl.reference";
   check-ocamlopt.byte-output;
 }
*)
