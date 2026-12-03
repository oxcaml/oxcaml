(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/uninterpreted_extensions.ml, an expect test. *)

(* Uninterpreted extension nodes are errors in module types, signatures,
   module expressions and structures. *)
module type S = [%ext]
[%%expect.error {|
File "_", line 1, characters 18-21:
Error: Uninterpreted extension 'ext'.
|}]


module type S = sig [%%ext] end
[%%expect.error {|
File "_", line 1, characters 23-26:
Error: Uninterpreted extension 'ext'.
|}]


module rec M : [%ext] = struct end
[%%expect.error {|
File "_", line 1, characters 17-20:
Error: Uninterpreted extension 'ext'.
|}]


module M = [%ext]
[%%expect.error {|
File "_", line 1, characters 13-16:
Error: Uninterpreted extension 'ext'.
|}]


module M = struct [%%ext] end
[%%expect.error {|
File "_", line 1, characters 21-24:
Error: Uninterpreted extension 'ext'.
|}]

