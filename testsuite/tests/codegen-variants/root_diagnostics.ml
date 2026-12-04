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

(* What a compilation and a link say about the installation, for a variant
   with frame pointers and for one with stack checks, where the compiler
   under test has them: each has another runtime than base, and what the
   script writes for it is compared with the reference.

   - With the tree of the variant itself as the library root (OCAMLLIB), a
     unit compiled for base is refused for what it was compiled for,
     whether it is linked or imported. The root has no tree for the variant
     under variants/, but it serves the variant: the error does not say
     that the root lacks it, and neither does the one for a runtime library
     that this root lacks.
   - With a root that has no tree for the variant and is not one, the same
     error does say so. A link that takes no unit from that root gets as
     far as the runtime library of the variant, which it does not find:
     that error has the same note.
   - A directory named with "+" is the one of the tree of the variant,
     when the tree has it, and else the one of the root, as when it is
     named by its absolute path. So a library that only the root has is
     refused for what it was compiled for, and what does not depend on the
     variant, an interface or a C header, is used.
   - With -runtime-variant and a runtime library that only exists for the
     base variant, what the error reports as missing is the file of
     that runtime library for the selected variant, and not the variant,
     which the installation provides. *)

let () = print_endline "not run"
