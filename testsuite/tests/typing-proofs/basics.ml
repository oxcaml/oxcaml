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

(* The [proofs] extension allows [assume_safe]. *)
let i = assume_safe_ 42
[%%expect {|
val i : int = 42
|}]

(* The [proofs] extension does not yet allow proofs. *)
let i = proven_safe_ 42
[%%expect {|
Line 1, characters 8-23:
1 | let i = proven_safe_ 42
            ^^^^^^^^^^^^^^^
Error: Proofs are not yet supported. Consider assume_safe_, which has no effect
|}]
