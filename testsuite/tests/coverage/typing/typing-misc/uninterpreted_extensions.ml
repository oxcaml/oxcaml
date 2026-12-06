(* TEST
 flags = "-keywords 5.3";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/uninterpreted_extensions.ml, an expect test. *)

(* Extension nodes that no ppx interpreted are errors, wherever they are. *)

let _ = [%foo] 1
[%%expect.error {|
File "_", line 1, characters 10-13:
Error: Uninterpreted extension 'foo'.
|}]


type _ Effect.t += E : int Effect.t
[%%expect.type {|
type _ Stdlib.Effect.t += E : int Effect.t
|}]
let f g = match g () with effect E, [%foo] -> 1 | _ -> 2
[%%expect.error {|
File "_", line 1, characters 38-41:
Error: Uninterpreted extension 'foo'.
|}]

