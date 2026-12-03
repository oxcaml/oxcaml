(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-layouts-void/unboxed_unit.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let f = function #(#(), #false) -> #()
[%%expect.warn {|
File "_", line 1, characters 8-38:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #(#(), #true)
|}]
[%%expect.type {|
val f : #(unit# * bool#) -> unit#
|}]



