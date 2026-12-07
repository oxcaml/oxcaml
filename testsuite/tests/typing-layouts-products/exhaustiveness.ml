(* TEST
   flags = "-w +8";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* This is a regression test. The example below used to give an exhaustiveness
   warning because we forgot a case in [Parmatch.simple_match]. *)

type t = A | B

let f t t' =
  match #(t,t') with
  | #(A, _) -> true
  | #(B, _) -> false
[%%expect.type {|

type t = A | B
val f : t -> ('a -> bool) @ local
|}]

type t = A | B
type r = #{ x : t; y : t }

let f t t' =
  match #{ x = t; y = t' } with
  | #{ x = A; y = _ } -> true
  | #{ x = B; y = _ } -> false
[%%expect.type {|
type t = A | B
type r = #{ x : t; y : t; }
val f : t -> (t -> bool) @ local
|}]

(* This is a regression test. The example below used to give
   #{y=A; _ } as a counterexample instead of #{y=A; x=B}. *)
let g t t' =
  match #{ x = t; y = t' } with
  | #{ x = A; _ } -> true
  | #{ y = B; _ } -> false
[%%expect.warn {|
Lines 2-4, characters 2-26:
2 | ..match #{ x = t; y = t' } with
3 |   | #{ x = A; _ } -> true
4 |   | #{ y = B; _ } -> false
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "#{y=A; x=B}"
|}]
[%%expect.type {|
val g : t -> (t -> bool) @ local
|}]

(* The same test as above, but for implicit unboxed records *)
type r = { x : t; y : t }

let f t t' =
  match #{ x = t; y = t' } with
  | #{ x = A; y = _ } -> true
  | #{ x = B; y = _ } -> false
[%%expect.type {|
type r = { x : t; y : t; }
val f : t -> t -> bool
|}]

let g t t' =
  match #{ x = t; y = t' } with
  | #{ x = A; _ } -> true
  | #{ y = B; _ } -> false
[%%expect.warn {|
Lines 2-4, characters 2-26:
2 | ..match #{ x = t; y = t' } with
3 |   | #{ x = A; _ } -> true
4 |   | #{ y = B; _ } -> false
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "#{y=A; x=B}"
|}]
[%%expect.type {|
val g : t -> t -> bool
|}]

(* oxcaml/oxcaml#7450, the second case was not reported as unused. The
   corresponding miscompilation is tested in [basic/patmatch.ml]. *)
type u = #{ a : int; b : int }

let redundant (x : u) =
  match x with
  | #{ a = _; b = _ } -> 0
  | #{ a = 1; b = _ } -> 1
[%%expect.warn {|
Line 6, characters 4-21:
6 |   | #{ a = 1; b = _ } -> 1
        ^^^^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
type u = #{ a : int; b : int; }
val redundant : u -> int
|}]

(* The same tests as above, but for implicit unboxed records *)
type u = { a : int; b : int }

let redundant (x : u) =
  match #{ a = x.a; b = x.b } with
  | #{ a = _; b = _ } -> 0
  | #{ a = 1; b = _ } -> 1
[%%expect.warn {|
Line 6, characters 4-21:
6 |   | #{ a = 1; b = _ } -> 1
        ^^^^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
type u = { a : int; b : int; }
val redundant : u -> int
|}]
