(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unicode/type_variable_names.ml, an expect test. *)

(* Type variables can have non-ASCII names. *)

type 'é t = 'é list
[%%expect.type {|
type 'é t = 'é list
|}]


let f (x : 'é t) = x
[%%expect.type {|
val f : 'é t -> 'é t
|}]

