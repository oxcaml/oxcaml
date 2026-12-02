(* Dependency of [link_code_errors.ml]: inlines [Link_code_errors_a.make] and
   therefore references its local function's exported code. *)

let f = Link_code_errors_a.make (Sys.opaque_identity 3)
