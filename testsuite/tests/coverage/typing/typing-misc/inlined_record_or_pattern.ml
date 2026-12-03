(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/inlined_record_or_pattern.ml, an expect test. *)

(* The argument of a constructor with an inlined record can be an
   or-pattern, but no part of it can be constrained, as the type of the
   inlined record can't be written. *)

type t = A of { x : int } | B of { x : int }
[%%expect.type {|
type t = A of { x : int; } | B of { x : int; }
|}]
let f = function A ({ x } | { x }) -> x | B _ -> 0
[%%expect.warn {|
File "_", line 1, characters 28-33:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : t -> int
|}]


let f = function A ({ x } | ({ x } : _)) -> x | B _ -> 0
[%%expect.error {|
File "_", line 1, characters 28-39:
Error: This form is not allowed as the type of the inlined record could escape.
|}]


(* Outside a pattern binding it, a variable cannot be the argument of a
   constructor with an inlined record. *)
let f = let g = (fun y -> y) in A g
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: The value g has type 'a -> 'a but an expression was expected of type
         t.A
|}]

