(* TEST
   flags = "-extension slice_rest";
   expect;
*)

(* The empty slice and slices with at least one element are all slices *)
let f = function [&| |] -> 0 | [&| _; .. |] -> 1
[%%expect{|
val f : 'a slice -> int = <fun>
|}]

(* Lengths below the minimum length of the variable-length patterns *)
let f = function [&: :] -> 0 | [&: _; _; .. :] -> 1
[%%expect{|
Line 1, characters 8-51:
1 | let f = function [&: :] -> 0 | [&: _; _; .. :] -> 1
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&: _ :]"

val f : 'a slice_imm -> int = <fun>
|}]

(* Lengths above the fixed lengths *)
let f = function [&| |] -> 0 | [&| _ |] -> 1
[%%expect{|
Line 1, characters 8-44:
1 | let f = function [&| |] -> 0 | [&| _ |] -> 1
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&| _ ; _ |]"

val f : 'a slice -> int = <fun>
|}]

(* Lengths below the fixed lengths *)
let f = function [&: _ :] -> 0 | [&: _; _ :] -> 1
[%%expect{|
Line 1, characters 8-49:
1 | let f = function [&: _ :] -> 0 | [&: _; _ :] -> 1
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&: :]"

val f : 'a slice_imm -> int = <fun>
|}]

(* Patterns of different lengths don't make each other unused *)
let f = function [&| 0 |] -> 0 | [&| 0; _ |] -> 1 | [&| 0 |] -> 2 | _ -> 3
[%%expect{|
Line 1, characters 52-60:
1 | let f = function [&| 0 |] -> 0 | [&| 0; _ |] -> 1 | [&| 0 |] -> 2 | _ -> 3
                                                        ^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.

val f : int slice -> int = <fun>
|}]

(* CR slice-patterns: the analyses treat every shape as its own constructor,
   so the counter-example can be matched by patterns of other shapes, here
   [[&| 0; 2 |]]. *)
let f = function [&| 1; .. |] -> 0 | [&| ..; 2 |] -> 1
[%%expect{|
Line 1, characters 8-54:
1 | let f = function [&| 1; .. |] -> 0 | [&| ..; 2 |] -> 1
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&| 0 ; .. |]"

val f : int slice -> int = <fun>
|}]

(* CR slice-patterns: a more precise counter-example would be [[&| 1 |]] *)
let f = function [&| 0; .. |] -> 0 | [&| _; _; _ |] -> 1
[%%expect{|
Line 1, characters 8-56:
1 | let f = function [&| 0; .. |] -> 0 | [&| _; _; _ |] -> 1
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&| 1 ; .. |]"

val f : int slice -> int = <fun>
|}]

(* CR slice-patterns: the last case is unused, but its shape is different from
   those of the other cases *)
let f = function [&| _ |] -> 0 | [&| _; _; .. |] -> 1 | [&| _; .. |] -> 2
[%%expect{|
Line 1, characters 8-73:
1 | let f = function [&| _ |] -> 0 | [&| _; _; .. |] -> 1 | [&| _; .. |] -> 2
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&| |]"

val f : 'a slice -> int = <fun>
|}]

(* [[&| ..; _ |]] covers [[&| 1; .. |]] *)
let f = function [&| |] -> 0 | [&| 1; .. |] -> 1 | [&| ..; _ |] -> 2
[%%expect{|
val f : int slice -> int = <fun>
|}]

(* This match is exhaustive, but is reported as partial: only rows of shape
   [Open { prefix = 1; suffix = 0 }] are considered for the slices of that
   shape *)
let f = function
  | [&| |] -> 0
  | [&| 1; .. |] -> 1
  | [&| _; ..; _ |] -> 2
  | [&| _ |] -> 3
[%%expect{|
Lines 1-5, characters 8-17:
1 | ........function
2 |   | [&| |] -> 0
3 |   | [&| 1; .. |] -> 1
4 |   | [&| _; ..; _ |] -> 2
5 |   | [&| _ |] -> 3
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&| 0 ; .. |]"

val f : int slice -> int = <fun>
|}]

(* This match is exhaustive, but it is reported as partial: a pattern with a
   rest is only considered for the shape of the first earlier case that it
   covers, here length 2 *)
let f = function
  | [&| _; _ |] -> 0
  | [&| true; .. |] -> 1
  | [&| false; .. |] -> 2
  | [&| |] -> 3
[%%expect{|
Lines 1-5, characters 8-15:
1 | ........function
2 |   | [&| _; _ |] -> 0
3 |   | [&| true; .. |] -> 1
4 |   | [&| false; .. |] -> 2
5 |   | [&| |] -> 3
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&| _ |]"

val f : bool slice -> int = <fun>
|}]

(* [[&| _; _; .. |]] does not cover [[&| 1; .. |]], which matches [[&| 1 |]] *)
let f = function [&| |] -> 0 | [&| 1; .. |] -> 1 | [&| _; _; .. |] -> 2
[%%expect{|
Line 1, characters 8-71:
1 | let f = function [&| |] -> 0 | [&| 1; .. |] -> 1 | [&| _; _; .. |] -> 2
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "[&| 0 ; .. |]"

val f : int slice -> int = <fun>
|}]

(* A sub-pattern is only unused if it is unused for all lengths *)
let f = function [&| 0; _ |] -> 0 | [&| (0 | 1); .. |] -> 1 | _ -> 2
[%%expect{|
val f : int slice -> int = <fun>
|}]

(* CR slice-patterns: warning 57 should fire here, since the rest is bound to
   different slices. *)
let f g = function
  | ([&| 0; .. as r |] | [&| .. as r; 0 |]) when g r -> 0
  | _ -> 1
[%%expect{|
val f : (int slice -> bool) -> int slice -> int = <fun>
|}]

let f g = function
  | ([&| 0; .. as r |] | [&| 1; .. as r |]) when g r -> 0
  | _ -> 1
[%%expect{|
val f : (int slice -> bool) -> int slice -> int = <fun>
|}]

(* Every case after the wildcard is unused *)
let f = function
  | _ -> 0
  | [&| .. |] -> 1
  | [&| _ |] -> 2
  | [&| 0; _; 1 |] -> 3
[%%expect{|
Line 3, characters 4-13:
3 |   | [&| .. |] -> 1
        ^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.

Line 4, characters 4-12:
4 |   | [&| _ |] -> 2
        ^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.

Line 5, characters 4-18:
5 |   | [&| 0; _; 1 |] -> 3
        ^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.

val f : int slice -> int = <fun>
|}]

(* The type of the first column is closed, although the match is exhaustive
   without closing it *)
let f = function
  | (`A, [&| 0 |]) -> 0
  | (_, [&| |]) -> 1
  | (_, [&| 1; .. |]) -> 2
  | (_, [&| ..; _ |]) -> 3
[%%expect{|
val f : [< `A ] * int slice -> int = <fun>
|}]

(* The second case is unused, and warning 57 is reported for it *)
let f g = function
  | [&| ..; _; _ |] -> 0
  | ([&| x; _ |] | [&| _; x |]) when g x -> 1
  | _ -> 2
[%%expect{|
Line 3, characters 4-31:
3 |   | ([&| x; _ |] | [&| _; x |]) when g x -> 1
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.

Line 3, characters 4-31:
3 |   | ([&| x; _ |] | [&| _; x |]) when g x -> 1
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 57 [ambiguous-var-in-pattern-guard]: Ambiguous or-pattern variables under
  guard; variable "x" appears in different places in different or-pattern
  alternatives.
  Only the first match will be used to evaluate the guard expression.
  (see manual section 13.5.4)

val f : ('a -> bool) -> 'a slice -> int = <fun>
|}]

(* Cases and sub-patterns of fixed lengths after open patterns that cover
   them are unused *)
let f = function
  | [&| _; .. |] -> 0
  | [&| 1 |] -> 1
  | _ -> 2
[%%expect{|
Line 3, characters 4-12:
3 |   | [&| 1 |] -> 1
        ^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.

val f : int slice -> int = <fun>
|}]

let f = function
  | [&| 0; .. |] -> 0
  | ([&| 0; 1 |] | [&| 1; 0 |]) -> 1
  | _ -> 2
[%%expect{|
Line 3, characters 5-16:
3 |   | ([&| 0; 1 |] | [&| 1; 0 |]) -> 1
         ^^^^^^^^^^^
Warning 12 [redundant-subpat]: this sub-pattern is unused.

val f : int slice -> int = <fun>
|}]
