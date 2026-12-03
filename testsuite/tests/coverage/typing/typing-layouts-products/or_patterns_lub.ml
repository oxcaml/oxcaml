(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-layouts-products/or_patterns_lub.ml (expect
   test): the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* Regression tests for oxcaml/oxcaml#8118: [Parmatch.lub] was missing cases
   for unboxed records, [#()] and [#true]/[#false], which caused or-patterns
   containing them to be compiled incorrectly. *)

(* Guarded or-patterns over an unboxed record. *)
type t = #{ a : int; b : bool }
[%%expect.type {|
type t = #{ a : int; b : bool; }
|}]

let f (c : t) (g : int -> bool) =
  match c with
  | (#{ a = x; b = true } | #{ a = x; b = false }) when g x -> 1
  | (#{ a = y; b = true } | #{ a = y; b = false }) when g y -> 2
  | _ -> 3
[%%expect.type {|
val f : t -> ((int -> bool) -> int) @ local
|}]

(* The same, for [#()]. *)
let f (c : #(int * unit# * bool)) (g : int -> bool) =
  match c with
  | (#(x, #(), true) | #(x, #(), false)) when g x -> 1
  | (#(y, #(), true) | #(y, #(), false)) when g y -> 2
  | _ -> 3
[%%expect.type {|
val f : #(int * unit# * bool) -> (int -> bool) -> int
|}]
