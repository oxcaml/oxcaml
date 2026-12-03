(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-scannable/external_array_operations.ml
   (expect test) as it was before Leo White (AI)'s tests: the items of it that
   reach code that no other test in stage 1 reaches, converted to oxpect. *)

(* There is a particularly tricky edge case that arises in Typeopt's
   [type_representable_layout]. More documentation is present there; this file
   tests the current behavior. *)

(* CR layouts-scannable: This signature seems needlessly restrictive
   (but this probably doesn't matter too much). *)
external weird_id : ('a : any mod separable). 'a array -> int = "%identity"
[%%expect.type {|
external weird_id : ('a : any separable). 'a array -> int = "%identity"
|}]
let weird_id' arr = weird_id arr
[%%expect.type {|
val weird_id' : ('a : any separable). 'a array -> int
|}]
