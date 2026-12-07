(* Dependency of [link_code_errors.ml]: inlining [make] in another unit causes
   it to allocate closures of [add], so this unit exports [add]'s code. *)

let[@inline always] make n =
  let[@inline never] add x = x + n in
  add
