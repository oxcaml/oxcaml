(* TEST
 modules = "header_path_.c";
 set OCAMLLIB = "${ocamlsrcdir}/stdlib";
 flags = "-I ${ocamlsrcdir}/stdlib/caml \
   -ccopt -UCAML_CODEGEN_VARIANT_EXPLICIT -ccopt -UWITH_FRAME_POINTERS \
   -ccopt -USTACK_CHECKS_ENABLED -ccopt -UWITH_ADDRESS_SANITIZER";
 split [
 | codegen_variant = "base"; macros = "base";
 | codegen_variant = "fp"; macros = "fp";
 | codegen_variant = "sc"; macros = "sc";
 | codegen_variant = "poll"; macros = "base";
 | codegen_variant = "fp-sc"; macros = "fp-sc";
 | codegen_variant = "asan-fp"; macros = "asan-fp";
 ]
 variant_available;
 compiler_directory_suffix = ".${codegen_variant}";
 reference = "${test_source_directory}/axis_macros.${macros}.reference";
 native;
*)

(* A directory of C headers named by a path inside the library root
   (here the root OCAMLLIB names) is looked up in the tree of the variant
   being compiled, like any other -I directory.  The stub includes m.h
   through that directory only, and the flags take back the axis macros
   that ocamlopt defines for every .c file it compiles, so that what the
   stub sees is what the header it reached defines: each variant tree's m.h
   describes that variant. *)

external header_macros : unit -> string = "header_macros"

let () = Printf.printf "defined:%s\n" (header_macros ())
