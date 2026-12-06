(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/coercion_absent_tag.ml, an expect test. *)

(* The type of [x] is [[ `A ]], with the tag `B absent (unification with
   [[< `A | `B ]] removed it). A closed variant type with fewer tags is a
   subtype of one with more. *)

let x = ((`A : [`A]) : [< `A | `B])
[%%expect.type {|
val x : [ `A ]
|}]
let y = (x :> [`A | `B])
[%%expect.type {|
val y : [ `A | `B ]
|}]

