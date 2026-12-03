(* TEST
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/principality_warnings.ml, with -principal, as the
   expect tool also runs it: the items of it that reach code that no other test
   in stage 1 reaches, converted to oxpect. *)

(* With [-principal], typing that depends on non-principal type information
   is warned about. *)

module type S = sig end
[%%expect.type {|
module type S = sig end
|}]
let g y = ignore (y : (module S)); [y; (module M)]
[%%expect.error {|
File "_", line 1, characters 47-48:
Error: Unbound module M
|}]
[%%expect.warn {|
File "_", line 1, characters 39-49:
Warning 18 [not-principal]: this module packing is not principal.
|}]

let g h = ignore (h : ?x:int -> int -> int); List.map h [1]
[%%expect.warn {|
File "_", line 1, characters 54-55:
Warning 19 [non-principal-labels]: eliminated omittable argument without principality.
|}]
[%%expect.type {|
val g : (?x:int -> int -> int) -> int list
|}]
