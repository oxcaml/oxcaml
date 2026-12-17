(* TEST
 oxpect.type;
*)

let f = function None -> 1
[%%expect.source {|
let f = function | None -> 1
|}]
[%%expect.warn {|
File "_", line 1, characters 8-26:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Some _
|}]

let g x =
  match x with
  | Either.Left (a, b) -> a + b
[%%expect.warn {|
File "_", lines 2-3, characters 2-31:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Right _
|}]

let h () = let unused = 1 in 2
[%%expect.warn {|
File "_", line 1, characters 15-21:
Warning 26 [unused-var]: unused variable unused.
|}]

