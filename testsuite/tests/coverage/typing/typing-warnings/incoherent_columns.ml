(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/incoherent_columns.ml, an expect test. *)

(* A field of type ['a. 'a] can be matched with patterns of different types,
   so a column of the pattern matrix can contain incompatible patterns. No
   value has such a field (other than by raising), so the checks are free to
   answer anything there: these tests show what they currently do. *)

type t = { x : 'a. 'a }
[%%expect.type {|
type t = { x : 'a. 'a; }
|}]
type 'a foo = Foo of 'a | Bar
[%%expect.type {|
type 'a foo = Foo of 'a | Bar
|}]


(* A wildcard after incompatible patterns is considered unused. *)
let f (v : t) = match v with { x = 3 } -> 0 | { x = "" } -> 1 | { x = _ } -> 2
[%%expect.warn {|
File "_", line 1, characters 64-73:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


(* So is a side of an or-pattern. *)
let f (v : t) b =
  match b, v with
  | true, { x = 3 } -> 0 | _, { x = "" } -> 1 | (true | false), { x = _ } -> 2
[%%expect.warn {|
File "_", line 2, characters 49-53:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> (bool -> int) @ local
|}]


let f (v : t) b =
  match v, b with
  | { x = 3 }, true -> 0
  | { x = "" }, _ -> 1
  | { x = None }, (true | false) -> 2
  | _ -> 3
[%%expect.type {|
val f : t -> (bool -> int) @ local
|}]


(* Guards using a variable bound on both sides of an or-pattern, after
   incompatible patterns: the first case is considered unused, and neither
   is reported as ambiguous. *)
let f (v : t) =
  match v with
  | { x = (3, Foo y) } -> y
  | { x = ((Foo y, _) | (_, Foo y)) } when y > 0 -> y
  | _ -> 0
[%%expect.warn {|
File "_", line 3, characters 4-37:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


let f (v : t) =
  match v with
  | { x = 3 } -> 0
  | { x = ((Foo y, _) | (_, Foo y)) } when y > 0 -> y
  | _ -> 0
[%%expect.type {|
val f : t -> int
|}]


(* A guarded case with an incompatible pattern doesn't match the
   counter-example. *)
let f (v : t) = match v with { x = 3 } when true -> 0 | { x = None } -> 1
[%%expect.warn {|
File "_", line 1, characters 16-73:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: {x=Some _}
|}]
[%%expect.type {|
val f : t -> int
|}]


(* The check for unused cases looks at the second column first, which leaves a
   coherent first column for each side of the or-pattern, so it finds the last
   case useful. But the search for the values it matches and the previous ones
   don't looks at the first column first, which is incoherent, finds none, and
   so reports the case as unused. *)
let f (v : t) b =
  match v, b with
  | { x = 3 }, true -> 0
  | { x = "" }, false -> 1
  | _, (true | false) -> 2
[%%expect.warn {|
File "_", line 4, characters 4-21:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : t -> (bool -> int) @ local
|}]


(* That search also skips a side of an or-pattern of the case that is
   incoherent with the previous cases. *)
let f (v : t) = match v with { x = "" } -> 0 | { x = (_ | 3) } -> 1
[%%expect.warn {|
File "_", line 1, characters 58-59:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]

