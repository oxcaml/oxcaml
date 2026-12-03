(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/unused_or_pattern_branches.ml, an expect test. *)

(* Branches of or-patterns that can't match any value not matched by the
   previous cases are reported as unused (warning 12); a case none of whose
   branches are useful is unused as a whole (warning 11). *)

type t = A | B | C | D
[%%expect.type {|
type t = A | B | C | D
|}]


(* The first branch of the or-pattern is unused, in one column or both. *)
let f = function (A, _) -> 0 | ((A | B), (A | B)) -> 1 | _ -> 2
[%%expect.warn {|
File "_", line 1, characters 33-34:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t * t -> int
|}]


let f = function (A, A) -> 0 | ((A | B), A) -> 1 | _ -> 2
[%%expect.warn {|
File "_", line 1, characters 33-34:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t * t -> int
|}]


let f = function (A, _) | (_, A) -> 0 | ((A | B), (A | B)) -> 1 | _ -> 2
[%%expect.warn {|
File "_", line 1, characters 42-43:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
File "_", line 1, characters 51-52:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t * t -> int
|}]


(* A branch that is useful for some values of the other column is used. *)
let f = function (A | B), (A | B) -> 0 | (A | C), (A | C) -> 1 | _ -> 2
[%%expect.type {|
val f : t * t -> int
|}]


let f = function A, A | B, B -> 0 | (A | B), (A | B) -> 1 | _ -> 3
[%%expect.type {|
val f : t * t -> int
|}]


let f =
  function A, _ -> 0 | (A | B), (A | B) -> 1 | (A | B | C), (A | C) -> 2 | _ -> 3
[%%expect.warn {|
File "_", line 1, characters 24-25:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
File "_", line 1, characters 48-49:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t * t -> int
|}]


(* A whole nested or-pattern is unused. *)
let f = function (A | B), _ -> 0 | ((A | B) | C), (A | B) -> 1 | _ -> 3
[%%expect.warn {|
File "_", line 1, characters 36-43:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t * t -> int
|}]


(* All the branches are unused. *)
let f = function A -> 0 | B -> 1 | (A | B) -> 2 | C | D -> 3
[%%expect.warn {|
File "_", line 1, characters 35-42:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


let f = function A, A -> 0 | (A | B), (A | B) -> 1 | (A | B), (A | B) -> 2 | _ -> 3
[%%expect.warn {|
File "_", line 1, characters 53-69:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : t * t -> int
|}]


(* Unused branches in the first, middle or last position, and in nested
   or-patterns on either side. *)
let f = function A -> 0 | (B | A | C) -> 1 | D -> 2
[%%expect.warn {|
File "_", line 1, characters 31-32:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


let f = function A -> 0 | (A | B | A) -> 1 | _ -> 2
[%%expect.warn {|
File "_", line 1, characters 27-28:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
File "_", line 1, characters 35-36:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


let f = function A -> 0 | (A | (A | B)) -> 1 | _ -> 2
[%%expect.warn {|
File "_", line 1, characters 27-28:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
File "_", line 1, characters 32-33:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


let f = function A | B -> 0 | (C | A) | B -> 1 | D -> 2
[%%expect.warn {|
File "_", line 1, characters 35-36:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
File "_", line 1, characters 40-41:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


let f = function A | C -> 0 | ((A | B) | (C | D)) -> 1
[%%expect.warn {|
File "_", line 1, characters 32-33:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
File "_", line 1, characters 42-43:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]

