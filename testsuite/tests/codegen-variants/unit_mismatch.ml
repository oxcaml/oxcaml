(* TEST
 readonly_files = "sc_unit.ml";
 split [
 | other = "fp";
 | other = "sc";
 | other = "poll";
 ]
 codegen_variant = "${other}";
 variant_available;
 compiler_directory_suffix = ".${other}";
 compiler_reference =
   "${test_source_directory}/unit_mismatch.${other}.reference";
 setup-ocamlopt.byte-build-env;
 module = "sc_unit.ml";
 ocamlopt.byte;
 codegen_variant = "base";
 module = "";
 binary_modules = "sc_unit";
 ocamlopt_byte_exit_status = "2";
 ocamlopt.byte;
 codegen_variant = "${other}";
 module = "sc_unit.ml";
 flags = "-for-pack Pack";
 ocamlopt_byte_exit_status = "0";
 ocamlopt.byte;
 codegen_variant = "base";
 module = "";
 flags = "-pack";
 all_modules = "sc_unit.cmx";
 binary_modules = "";
 program = "pack.cmx";
 ocamlopt_byte_exit_status = "2";
 ocamlopt.byte;
 flags = "-a";
 program = "archive.cmxa";
 ocamlopt.byte;
 flags = "-shared";
 program = "plugin.cmxs";
 ocamlopt.byte;
 check-ocamlopt.byte-output;
*)

(* Linking a unit compiled for another codegen variant must be rejected
   with a clear codegen-configuration error: each alternative compiles the
   unit for a variant that differs from base by one axis (frame pointers,
   stack checks, poll insertion) and links it for base.  Packing it for
   base (-pack), putting it in an archive (-a) and making a plugin of it
   (-shared) are rejected in the same way. *)

let () = print_endline "should not link"
