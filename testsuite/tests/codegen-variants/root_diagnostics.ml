(* TEST
 set OCAMLLIB = "${ocamlsrcdir}/stdlib";
 readonly_files = "link_guard_unit.ml";
 tool = "sh ${test_source_directory}/root_diagnostics.sh";
 split [
 | codegen_variant = "+fp"; compiler_directory_suffix = ".fp";
 | codegen_variant = "+sc"; compiler_directory_suffix = ".sc";
 ]
 variant_available;
 setup-ocamlopt.byte-build-env;
 script = "${tool} ${stdlib} ${ocamlrun} ${ocamlopt_byte}";
 script;
 output = "diagnostics.output";
 check-program-output;
*)

(* What the errors of a link say about the installation, for a variant with
   frame pointers and for one with stack checks, where the compiler under
   test has them: each has another runtime than base, and what the script
   writes for it is compared with the reference.

   - With a root that has no tree for the variant, a unit compiled for
     the other variant is refused for what it was compiled for, and the
     error says that the root lacks the variant.
   - With -runtime-variant and a runtime library that only exists for the
     base variant, what the error reports as missing is the file of
     that runtime library for the selected variant. *)

let () = print_endline "not run"
