(* TEST
 oxpect;
*)

(* oxpect only rewrites expectations, where they are: what is between an
   item and its expectations, such as [;;], comments and blank lines, stays
   as it is. *)

let f (Some x) = x + 1;; (* f *)

[%%expect.warn {|
Line 1, characters 6-14:
1 | let f (Some x) = x + 1;; (* f *)
          ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}];;

(fun (Some x) -> x) (Some 1)
(* a comment
   over two lines *)
;;
[%%expect.warn {|
Line 1, characters 5-13:
1 | (fun (Some x) -> x) (Some 1)
         ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}];;

(* An expectation that is now empty stays, empty. *)

let () = ()
[%%expect.type {|
|}]

(* A new kind of expectation goes just before the item's existing ones. *)

let g (Some x) = x (* g *)
[%%expect.warn {|
Line 1, characters 6-14:
1 | let g (Some x) = x (* g *)
          ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}]
[%%expect.type {|
val g : 'a option -> 'a
|}]
