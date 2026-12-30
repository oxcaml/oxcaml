(* TEST
 flambda2;
 flags += " -g -flambda2-expert-phantom-lets -dflambda-invariants";
 native;
*)

[@@@ocaml.flambda_o3]

(* Simplifying [fst pair] leaves only a phantom let referring to the symbol
   of the lifted pair. The flow analysis must count this use. *)
let x =
  let a = Sys.opaque_identity 3 in
  let pair = a, 2 in
  fst pair

(* The closure of [f] is lifted, and [f] is inlined. This used to fail even
   without invariant checks: "code ID ... not bound" in To_cmm. *)
let y =
  let[@inline always] f n = n + 1 in
  f 42

(* The lifted [pair] depends on [a], a continuation parameter with no other
   use. This also used to fail without invariant checks. *)
let[@inline never] g x = x + 1

let z =
  let a = g 3 in
  let pair = a, 2 in
  let _unused = pair in
  5

let () = assert (x = 3 && y = 43 && z = 5)
