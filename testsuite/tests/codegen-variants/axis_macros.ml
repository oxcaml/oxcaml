(* TEST
 modules = "axis_macros_.c";
 split [
 | codegen_variant = "base";
 | codegen_variant = "fp";
 | codegen_variant = "sc";
 | codegen_variant = "fp-sc";
 | codegen_variant = "asan-fp";
 ]
 variant_available;
 compiler_directory_suffix = ".${codegen_variant}";
 reference =
   "${test_source_directory}/axis_macros.${codegen_variant}.reference";
 native;
*)

(* A C stub compiled by ocamlopt sees exactly the axis macros of the codegen
   variant being compiled: each alternative compiles the stub for one
   variant and prints the macros it found defined. *)

external axis_macros : unit -> string = "axis_macros"

let () = Printf.printf "defined:%s\n" (axis_macros ())
