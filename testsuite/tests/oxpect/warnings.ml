(* TEST
 oxpect;
*)

(* Warnings are recorded in [%%expect.warn] after the item that causes them,
   with locations relative to the item. *)

let f = function None -> 1
[%%expect.warn {|
Line 1, characters 8-26:
1 | let f = function None -> 1
            ^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Some _"
|}]

let g x =
  match x with
  | Either.Left (a, b) -> a + b
[%%expect.warn {|
Lines 2-3, characters 2-31:
2 | ..match x with
3 |   | Either.Left (a, b) -> a + b
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Right _"
|}]

let h () = let unused = 1 in 2
[%%expect.warn {|
Line 1, characters 15-21:
1 | let h () = let unused = 1 in 2
                   ^^^^^^
Warning 26 [unused-var]: unused variable "unused".
|}]
