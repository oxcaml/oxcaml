(* TEST
 flags = "-extension layouts_beta";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/untagged_layout_poly.ml, an expect test. *)

(* A layout-polymorphic type can't be untagged, even when it is a type
   constructor: it may not be an immediate. *)
type ('a : any) u = { x : 'a } [@@unboxed]
[%%expect.type {|
type ('a : any) u = { x : 'a; } [@@unboxed]
|}]
external f : ('a : any). ('a u [@untagged]) -> unit = "f" "g" [@@layout_poly]
[%%expect.error {|
File "_", line 1, characters 26-30:
Error: Don't know how to untag this type. Only int, and
       other immediate types can be untagged.
|}]

