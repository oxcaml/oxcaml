(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/absent_variant_tags.ml, an expect test. *)

(* Patterns for tags that are not in the type of the matched value (here, an
   upper bound) match nothing. *)

let f (x : [< `A | `B]) = match x with `A -> 0 | `C -> 1 | `B -> 2
[%%expect.warn {|
File "_", line 1, characters 49-51:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : [< `A | `B ] -> int
|}]


let f (x : [< `A | `B] option) =
  match x with Some `A -> 0 | Some (`C | `B) -> 1 | None -> 2
[%%expect.warn {|
File "_", line 1, characters 36-38:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : [< `A | `B ] option -> int
|}]


let f (x : [< `A | `B] * bool) =
  match x with (`A, _) -> 0 | (`C, true) -> 1 | (`B, _) -> 2 | (_, false) -> 3
[%%expect.warn {|
File "_", line 1, characters 30-40:
Warning 11 [redundant-case]: this match case is unused.
File "_", line 1, characters 63-73:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : [< `A | `B ] * bool -> int
|}]


type _ t = Int : int t | Bool : bool t
[%%expect.type {|
type _ t = Int : int t | Bool : bool t
|}]
let f (x : [< `A | `B] * int t) =
  match x with (`A, _) -> 0 | (`C, Int) -> 1 | (`B, _) -> 2
[%%expect.warn {|
File "_", line 1, characters 30-39:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : [< `A | `B ] * int t -> int
|}]


(* So they can be refuted. *)
let f (x : [< `A | `B] * int t) =
  match x with (`A, Int) -> 0 | (`C, _) -> . | (`B, _) -> 2
[%%expect.type {|
val f : [< `A | `B ] * int t -> int
|}]


let f (x : [< `A | `B]) = match x with `C -> . | `A -> 0 | `B -> 2
[%%expect.type {|
val f : [< `A | `B ] -> int
|}]


(* A tag of the type of the patterns that no pattern matches (here [`C], which
   is only in the annotation) is removed from the type, *)
let f = function (`A : [< `A | `B | `C]) -> 0 | `B -> 1
[%%expect.type {|
val f : [< `A | `B ] -> int
|}]


(* and isn't proposed by counter-examples. *)
let f = function (true, (`A : [< `A | `B | `C])) -> 0 | (false, `B) -> 1
[%%expect.warn {|
File "_", line 1, characters 8-72:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (true, `B)
|}]
[%%expect.type {|
val f : bool * [< `A | `B ] -> int
|}]


(* The search for the values that a case matches and the previous ones don't
   (to check that they aren't all unreachable) skips absent tags too: in the
   case, *)
let f (x : [< `A | `B] * bool) =
  match x with (`B, true) -> 0 | ((`C | `B), _) -> 1
[%%expect.warn {|
File "_", line 1, characters 35-37:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : [< `B ] * bool -> int
|}]


(* including once no previous case is left, *)
let f (x : [< `A | `B] * [< `D | `E]) =
  match x with (`B, `D) -> 0 | ((`A, `C) | (`B, (`D | `E))) -> 1
[%%expect.warn {|
File "_", line 1, characters 2-64:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (`A, (`D|`E))
File "_", line 1, characters 32-40:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
File "_", line 1, characters 49-51:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : [< `A | `B ] * [< `D | `E ] -> int
|}]


(* and in the previous cases. *)
let f (x : [< `A | `B] * int) =
  match x with (`A, (1 | 2)) -> 0 | (`C, (2 | 3)) -> 1 | (_, (2 | 3)) -> 2
[%%expect.warn {|
File "_", line 1, characters 2-74:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (`A, 0)
File "_", line 1, characters 36-49:
Warning 11 [redundant-case]: this match case is unused.
File "_", line 1, characters 62-63:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : [< `A ] * int -> int
|}]

