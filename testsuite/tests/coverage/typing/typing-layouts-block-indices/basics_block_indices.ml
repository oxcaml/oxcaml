(* TEST
 include stdlib_stable;
 (* CR-soon lmaurer: Remove this flag when [any] in blocks leaves beta *)

(* From testsuite/tests/typing-layouts-block-indices/basics_block_indices.ml
   (expect test): the items of it that reach code that no other test in stage 1
   reaches, converted to oxpect. *)

 flags = "-extension layouts_beta";
 oxpect;
*)

open Stdlib_stable
[%%expect.error {|
File "_", line 1, characters 5-18:
Error: Unbound module Stdlib_stable
|}]

(*******************)
(* Private records *)

type t = private { i : int; mutable j : int }
[%%expect.type {|
type t = private { i : int; mutable j : int; }
|}]

let bad () = (.j)
[%%expect.error {|
File "_", line 1, characters 15-16:
Error: Block indices do not support private types in mutable positions.
|}]
let use_bad () = bad 0
[%%expect.error {|
File "_", line 1, characters 17-20:
Error: Unbound value bad
|}]
