(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/principality_warnings.ml, an expect test. *)

(* With [-principal], typing that depends on non-principal type information
   is warned about. *)

module type S = sig end
[%%expect.type {|
module type S = sig end
|}]
module M = struct end
[%%expect.type {|
module M : sig end
|}]
let g y = ignore (y : (module S)); [y; (module M)]
[%%expect.type {|
val g : (module S) -> (module S) list
|}]


let g h = ignore (h : ?x:int -> int -> int); List.map h [1]
[%%expect.type {|
val g : (?x:int -> int -> int) -> int list
|}]

