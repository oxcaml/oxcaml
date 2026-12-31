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
