(* TEST
 include ocamlcommon;
 split [
 | codegen_variant = "base";
 | codegen_variant = "fp";
 | codegen_variant = "sc";
 | codegen_variant = "poll";
 | codegen_variant = "fp-sc";
 | codegen_variant = "fp-poll";
 | codegen_variant = "poll-sc";
 | codegen_variant = "fp-poll-sc";
 | codegen_variant = "asan-fp";
 | codegen_variant = "asan-fp-poll";
 ]
 variant_available;
 compiler_directory_suffix = ".${codegen_variant}";
 native;
*)

(* [include ocamlcommon] names directories of the base codegen variant.
   For a block that selects a variant, ocamltest resolves them in that
   variant's library tree, whose compiler-libs directory has the variant's
   own build of the compiler's libraries: a program that uses them can be
   built for every variant.  With the base variant's build, the
   compilation or the link would be refused. *)

let () =
  let expression = Parse.expression (Lexing.from_string "f x + 1") in
  Format.printf "%a@." Pprintast.expression expression
