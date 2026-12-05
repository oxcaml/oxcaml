(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-block-indices/atomic_field_index.ml, an expect test. *)

(* The index of an atomic field is an [idx_atomic]. *)
type t = { mutable x : int [@atomic]; y : int }
[%%expect.type {|
type t = { mutable x : int [@atomic]; y : int; }
|}]
let i = (.x)
[%%expect.type {|
val i : (t, int) idx_atomic
|}]

