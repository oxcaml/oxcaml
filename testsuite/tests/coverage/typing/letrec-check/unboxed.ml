(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/letrec-check/unboxed.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* CR layouts: Using layout annotations here is not backward-compatible.
   We can delete this when internal ticket 1110 is resolved.
*)
type r = R of r list [@@unboxed]
[%%expect.type {|
type r = R of r list [@@unboxed]
|}]
let rec a = R [a]
[%%expect.type {|
val a : r
|}]
;;

type t = {x: int64} [@@unboxed]
[%%expect.type {|
type t = { x : int64; } [@@unboxed]
|}]
let rec x = {x = y} and y = 3L
[%%expect.error {|
File "_", line 1, characters 12-19:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;
