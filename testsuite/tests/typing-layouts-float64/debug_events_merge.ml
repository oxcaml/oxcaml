(* TEST
 flags = "-g";
 include stdlib_upstream_compatible;
 bytecode;
*)

(* Regression test for oxcaml/oxcaml#8167 and #7895. With [-g], the after
   event of an unboxing primitive whose argument is a field of another
   unit's global used to be merged with a preceding before event that
   belonged to a different parent event, and [ocamlc] failed with
   [Fatal error: Bytegen.merge_repr]. *)

external unbox_float : float -> float# = "%unbox_float"
external box_float : float# -> float = "%box_float"

let float_ref (r : float ref) =
  let x0 = unbox_float !r in
  let x1 = unbox_float infinity in
  #(x0, x1)

let int64_div x =
  let _n = x / 7 in
  let h = Stdlib_upstream_compatible.Int64_u.of_int64 Int64.max_int in
  Stdlib_upstream_compatible.Int64_u.to_int64 h

let g = Sys.opaque_identity succ

let unused_after_call () =
  let _i = g 0 in
  let _f = unbox_float nan in
  0

let () =
  let #(a, b) = float_ref (ref 1.5) in
  Printf.printf "%g %g\n" (box_float a) (box_float b);
  Printf.printf "%Ld\n" (int64_div 14);
  Printf.printf "%d\n" (unused_after_call ())
