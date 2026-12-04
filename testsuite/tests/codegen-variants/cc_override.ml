(* TEST
 modules = "cc_override_.c";
 flags = "-cc 'sh ${test_source_directory}/cc_override.sh ${cc}'";
 file = "${test_source_directory}/cc_override.sh";
 file-exists;
 {
   native;
 }{
   split [
   | codegen_variant = "base";
   | codegen_variant = "fp";
   | codegen_variant = "sc";
   | codegen_variant = "fp-sc";
   | codegen_variant = "asan-fp";
   ]
   variant_available;
   compiler_directory_suffix = ".${codegen_variant}";
   native;
 }
*)

(* A C compiler given with -cc replaces the configured command and its
   flags, among them the ones that the base variant needs.  ocamlopt
   therefore gives it the flags of every axis that is on:
   -fno-omit-frame-pointer for a stub of a
   variant with frame pointers, and -fsanitize=address, for the stub and
   for the link, under AddressSanitizer (without it at the link, the
   program of an AddressSanitizer variant does not link).  The first block
   is the variant of the test run, which is base unless the run selects
   another one; the alternatives of the second each select one. *)

external frame_pointers : unit -> bool = "cc_override_frame_pointers"

external sanitizer : unit -> bool = "cc_override_sanitizer"

let () =
  Printf.printf
    "-fno-omit-frame-pointer exactly when the variant has frame pointers: %b\n"
    (frame_pointers ());
  Printf.printf
    "-fsanitize=address exactly when the variant has AddressSanitizer: %b\n"
    (sanitizer ())
