(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/variant_rows_in_patterns.ml, an expect test. *)

(* Matching values of variant types that may but needn't have a tag: the
   pattern's expected type keeps the tags that must be present. *)

let f (x : [< `A | `B > `A ]) = match x with `A -> 1 | _ -> 2
[%%expect.type {|
val f : [< `A | `B > `A ] -> int
|}]


let f x = match (x : [< `A | `B > `A ] list) with [`A] -> 1 | _ -> 2
[%%expect.type {|
val f : [< `A | `B > `A ] list -> int
|}]

