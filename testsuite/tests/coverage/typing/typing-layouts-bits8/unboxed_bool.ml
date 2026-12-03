(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-layouts-bits8/unboxed_bool.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let f (#false | #false) = #true
[%%expect.warn {|
File "_", line 1, characters 6-23:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #true
File "_", line 1, characters 16-22:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : bool# -> bool#
|}]



let f = function #true -> #false | #true -> #false
[%%expect.warn {|
File "_", line 1, characters 8-50:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #false
File "_", line 1, characters 35-40:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : bool# -> bool#
|}]



