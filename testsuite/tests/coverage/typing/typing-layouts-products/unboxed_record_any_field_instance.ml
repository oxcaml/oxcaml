(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-products/unboxed_record_any_field_instance.ml, an expect test. *)

(* [u]'s declaration only knows that its field [x] has layout [any], so its
   kind is [any & value]. An instance's kind is recomputed from its
   arguments: [float# u] is [float64 & value], which is representable, so it
   can be an array element. *)
type ('a : any) u = #{ x : 'a; y : int }
[%%expect.type {|
type ('a : any) u = #{ x : 'a; y : int; }
|}]
let k () : float# u array = [||]
[%%expect.type {|
val k : unit -> float# u array
|}]

