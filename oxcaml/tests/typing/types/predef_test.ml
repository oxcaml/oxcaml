(* Types built by [Predef]'s constructors of predefined types. *)

open Types_test_util

let () =
  section "type_or_null";
  let ty = Predef.type_or_null Predef.type_int in
  Printf.printf "%s\n" (Format.asprintf "%a" Printtyp.type_expr ty)
