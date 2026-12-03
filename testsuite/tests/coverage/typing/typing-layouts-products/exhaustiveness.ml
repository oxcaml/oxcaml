(* TEST
   flags = "-w +8";
   oxpect;
*)

(* From testsuite/tests/typing-layouts-products/exhaustiveness.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t = A | B
[%%expect.type {|
type t = A | B
|}]
type r = #{ x : t; y : t }
[%%expect.type {|
type r = #{ x : t; y : t; }
|}]

let f t t' =
  match #{ x = t; y = t' } with
  | #{ x = A; y = _ } -> true
  | #{ x = B; y = _ } -> false
[%%expect.type {|
val f : t -> t -> bool
|}]

(* This is a regression test. The example below used to give
   #{y=A; _ } as a counterexample instead of #{y=A; x=B}. *)
let g t t' =
  match #{ x = t; y = t' } with
  | #{ x = A; _ } -> true
  | #{ y = B; _ } -> false
[%%expect.warn {|
File "_", lines 1-3, characters 2-26:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #{y=A; x=B}
|}]
[%%expect.type {|
val g : t -> t -> bool
|}]
