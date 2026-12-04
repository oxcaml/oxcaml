(* TEST
 flags = "-I +compiler-libs";
 libraries = "ocamlcommon";
 split [
 | codegen_variant = "base";
 | codegen_variant = "fp";
 | codegen_variant = "sc";
 | codegen_variant = "fp-sc";
 | codegen_variant = "poll";
 | codegen_variant = "asan-fp";
 | codegen_variant = "fp-poll";
 | codegen_variant = "poll-sc";
 | codegen_variant = "fp-poll-sc";
 | codegen_variant = "asan-fp-poll";
 ]
 variant_available;
 file = "${stdlib}/compiler-libs";
 file-exists;
 compiler_directory_suffix = ".${codegen_variant}";
 native;
*)

(* A program that links the compiler's own libraries can be built for every
   codegen variant of one installation: the library tree of each variant
   has its own build of them (the linker would refuse the base
   variant's). *)

let () =
  let structure = Parse.implementation (Lexing.from_string "let x = 1 + 2") in
  Printf.printf "parsed %d structure item\n" (List.length structure)
