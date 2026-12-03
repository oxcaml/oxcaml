(* TEST
 flags = "-principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-fstclassmod/unpack_principality.ml, an expect test. *)

(* Unpacking a module whose package type was inferred from an earlier use
   of the expression is not principal; with an annotation on the parameter,
   it is. *)
module type S = sig val x : int end
[%%expect.type {|
module type S = sig val x : int end
|}]
let f x = ignore (x : (module S)); let module M = (val x) in M.x
[%%expect.warn {|
File "_", line 1, characters 50-57:
Warning 18 [not-principal]: this module unpacking is not principal.
|}]
[%%expect.type {|
val f : (module S) -> int
|}]


let g (x : (module S)) = let module M = (val x) in M.x
[%%expect.type {|
val g : (module S) -> int
|}]

