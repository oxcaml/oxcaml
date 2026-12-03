(* TEST
 flags = "-extension layout_poly_alpha";
 flambda2;
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/mixed-blocks/mixed_tuples.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* There is a cap on the number of elements in the scannable prefix. The error
   is reported when the mixed tuple is built, since [t_capped] doesn't get a
   decl. *)
type ptr = string
[%%expect.type {|
type ptr = string
|}]
type t_capped =
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    ptr * ptr * ptr * ptr * ptr * ptr * ptr *
    float#
[%%expect.type {|
type t_capped =
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * ptr * 
    ptr * ptr * float#
|}]

let p : ptr = "p"
[%%expect.type {|
val p : ptr
|}]
let capped : t_capped =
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
    #1.0
  )
[%%expect.error {|
File "_", lines 1-19, characters 2-3:
Error: Mixed tuples may contain at most 254 value fields prior to the flat suffix, but this one contains 255.
|}]
[%%expect.type {|
val capped : t_capped
|}]
