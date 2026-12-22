(* TEST
 flambda2;
 flags += " -g -flambda2-expert-phantom-lets -dflambda-invariants";
 native;
*)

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

let () = assert (x = 3 && y = 43)
