(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/unboxed_record_of_value.ml, an expect test. *)

(* An unboxed record with a single field of layout value is represented as
   that field, so code handling it compiles as code handling the field. *)
type r = #{ s : string }
[%%expect.type {|
type r = #{ s : string; }
|}]
let f (x : r) = x
[%%expect.type {|
val f : r -> r
|}]
let g (x : r) = x.#s
[%%expect.type {|
val g : r -> string
|}]
let h (a : r array) = a.(0)
[%%expect.type {|
val h : r array -> r
|}]

