(* TEST
 toplevel;
*)

(* Regression test for oxcaml/oxcaml#7895: the toplevel compiles phrases
   with debug events, and an unused [float#] let after an unknown call
   used to fail with [Fatal error: Bytegen.merge_repr]. *)

external unbox_float : float -> float# = "%unbox_float";;
let g = Sys.opaque_identity succ;;
let x = let _i = g 0 in let _f = unbox_float nan in 0;;
