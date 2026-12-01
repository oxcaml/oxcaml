(* TEST
 readonly_files = "sc_unit.ml";
 {
   codegen_variant = "sc";
   variant_available;
   compiler_directory_suffix = ".sc";
   compiler_reference = "${test_source_directory}/sc_mismatch.compilers.reference";
   setup-ocamlopt.byte-build-env;
   module = "sc_unit.ml";
   ocamlopt.byte;
   codegen_variant = "base";
   module = "";
   binary_modules = "sc_unit";
   ocamlopt_byte_exit_status = "2";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 } {
   codegen_variant = "poll";
   variant_available;
   compiler_directory_suffix = ".poll";
   compiler_reference = "${test_source_directory}/sc_mismatch.poll.reference";
   setup-ocamlopt.byte-build-env;
   module = "sc_unit.ml";
   ocamlopt.byte;
   codegen_variant = "base";
   module = "";
   binary_modules = "sc_unit";
   ocamlopt_byte_exit_status = "2";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* Linking a unit compiled with -stack-checks into a -no-stack-checks link
   must be rejected with a clear codegen-configuration error, and so must
   linking a unit compiled with poll insertion into a link without. *)

let () = print_endline "should not link"
