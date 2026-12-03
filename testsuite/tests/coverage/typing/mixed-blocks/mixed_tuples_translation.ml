(* TEST
 flags = "-extension layout_poly_alpha";
 flambda2;
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/mixed-blocks/mixed_tuples.ml (expect test): items of it
   whose translation oxpect reaches only when no later item fails in translation
   (oxpect translates the items of a file last to first, and stops at the first
   error), converted to oxpect. *)

(* There is a cap on the number of elements in the scannable prefix. The error
   is reported when the mixed tuple is built, since [t_capped] doesn't get a
   decl. *)
type ptr = string
[%%expect.type {|
type ptr = string
|}]

let p : ptr = "p"
[%%expect.type {|
val p : ptr
|}]

let poly_capped_err =
  let poly_ mk x =
    (
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      p, p, p, p, p, p, p, p, p, p, p, p, p, p, p,
      x
    )
  in
  let _ = mk #1.0 in
  ()
[%%expect.error {|
File "_", lines 2-20, characters 4-5:
Error: Mixed blocks may contain at most 254 value fields prior to the flat suffix, but this one contains 255.
|}]
[%%expect.type {|
val poly_capped_err : unit
|}]
