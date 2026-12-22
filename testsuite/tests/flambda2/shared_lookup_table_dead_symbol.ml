(* TEST
 flambda2;
 flags += " -dflambda-invariants";
 native;
*)

[@@@ocaml.flambda_o3]

(* Simplifying [Iarray.length] makes the array dead. When the upwards pass
   turns the [match] into a lookup table with the same contents, it must not
   reuse the dead array's symbol. *)

type t =
  | A
  | B
  | C

external box : float# -> float = "%box_float"

let n = Iarray.length [: 1.; 2.; 4. :]

let r = box (match Sys.opaque_identity B with A -> #1. | B -> #2. | C -> #4.)

let () = assert (n = 3 && r = 2.)
