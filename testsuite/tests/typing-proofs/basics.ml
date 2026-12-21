(* TEST
 flags = "-extension proofs";
 expect;
*)

(* The [proofs] extension does not imply the [laws] extension. *)
law_? trivial : 2 + 2 = 4
[%%expect {|
Line 1, characters 0-25:
1 | law_? trivial : 2 + 2 = 4
    ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The extension "laws" is disabled and cannot be used
|}]

(* Provable laws require *both* the [laws] *and* [proofs] extensions. *)
law_ trivial : 2 + 2 = 4
[%%expect {|
Line 1, characters 0-24:
1 | law_ trivial : 2 + 2 = 4
    ^^^^^^^^^^^^^^^^^^^^^^^^
Error: The extension "laws" is disabled and cannot be used
|}]

(* The [proofs] extension allows [assume_safe]. *)
let assume = assume_safe_ 42
let proven = proven_safe_ 42
[%%expect {|
val assume : int = 42
val proven : int = 42
|}]
