(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-box/mixed_record_field.ml, an expect test. *)

(* A field of a boxed kind is a value field in a mixed record. *)
type b : float64 box
[%%expect.type {|
type b : float64 box
|}]
type r = { x : b; y : float# }
[%%expect.type {|
type r = { x : b; y : float#; }
|}]

