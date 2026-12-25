(* Alternate version of [link_code_errors_a.ml] with the same interface and
   symbols, but [make] is not inlined so [add]'s code is not exported. *)

let[@inline never] make n =
  let[@inline never] add x = x + n in
  add
