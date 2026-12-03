(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/unused_guarded_or_pattern.ml, an expect test. *)

(* A guarded case after a catch-all is unused. *)
let f x = match x with _ -> 0 | Some y when y > 0 -> y
[%%expect.warn {|
File "_", line 1, characters 32-38:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : int option -> int
|}]


(* CR-someday: when its pattern is an or-pattern binding a variable, the
   compiler crashes instead. *)
(* Moved to unused_guarded_or_pattern_crash.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

