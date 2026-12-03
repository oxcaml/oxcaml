(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-box/box_reductions.ml, an expect test. *)

(* A box of an unboxed tuple is a tuple. *)

let f (x : #(int * string) box) = x
[%%expect.type {|
val f : int * string -> int * string
|}]
let g (x : #(int * string) box) : int * string = x
[%%expect.type {|
val g : int * string -> int * string
|}]


(* A box of an abstract type isn't a record. *)

type r = { a : int }
[%%expect.type {|
type r = { a : int; }
|}]
type ab
[%%expect.type {|
type ab
|}]
let f (x : ab box) = x.a
[%%expect.error {|
File "_", line 1, characters 21-22:
Error: The field access x.a has type ab box
       but an expression was expected of type r
       Type ab is not compatible with type r#
|}]

