(* TEST
 oxpect;
*)

(* A [;;], [;] or comment after an item stays on the item's line:
   expectations that oxpect adds go after it, and end with [;;] themselves
   after a [;;], as an expression may follow. *)

let f (Some x) = x + 1;;
[%%expect.warn {|
Line 1, characters 6-14:
1 | let f (Some x) = x + 1;;
          ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}];;

(fun (Some x) -> x) (Some 1);;
[%%expect.warn {|
Line 1, characters 5-13:
1 | (fun (Some x) -> x) (Some 1);;
         ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}];;

let g (Some x) = x (* g *)
[%%expect.warn {|
Line 1, characters 6-14:
1 | let g (Some x) = x (* g *)
          ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}]

let k (Some x) = x
[%%expect.warn {|
Line 1, characters 6-14:
1 | let k (Some x) = x
          ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}]

let h (Some x) = x;; (* h *)
[%%expect.warn {|
Line 1, characters 6-14:
1 | let h (Some x) = x;; (* h *)
          ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}];;

(fun (Some x) -> x) (Some 2);
[%%expect.warn {|
Line 1, characters 5-13:
1 | (fun (Some x) -> x) (Some 2);
         ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}]
