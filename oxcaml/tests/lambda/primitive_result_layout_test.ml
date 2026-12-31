(* [Lambda.primitive_result_layout] must answer a layout that admits every value
   that the primitive can return. *)

let () =
  (* [Lambda.primitive_result_layout] is not available in bytecode. *)
  Clflags.set_target Native;
  Format.printf "%%peek of a tagged integer or null: %a@." Printlambda.layout
    (Lambda.primitive_result_layout (Ppeek Ppp_tagged_immediate))
