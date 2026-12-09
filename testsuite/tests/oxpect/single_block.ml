(* TEST
 oxpect;
*)

(* When the messages about the items since the previous expectations
   include an error, they are all in one [%%expect.error], in the order the
   compiler gives them, as in an expect test. Warnings alone are in
   [%%expect.warn]. *)

let f = function 0 -> 1
let g = f undefined
let h = function 1 -> 2
[%%expect.error {|
Line 1, characters 8-23:
1 | let f = function 0 -> 1
            ^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "1"

Line 2, characters 10-19:
2 | let g = f undefined
              ^^^^^^^^^
Error: Unbound value "undefined"

Line 3, characters 8-23:
3 | let h = function 1 -> 2
            ^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "0"
|}]

let k = function 0 -> 1
[%%expect.warn {|
Line 1, characters 8-23:
1 | let k = function 0 -> 1
            ^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "1"
|}]
