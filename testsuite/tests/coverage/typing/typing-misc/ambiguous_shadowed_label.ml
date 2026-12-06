(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/ambiguous_shadowed_label.ml, an expect test. *)

(* The ambiguity warning distinguishes shadowed types with the same name. *)

[@@@warning "+41"]
type r = { l : int }
[%%expect.type {|
type r = { l : int; }
|}]
type r = { l : int }
[%%expect.type {|
type r = { l : int; }
|}]
let f x = x.l
[%%expect.type {|
val f : r -> int
|}]

