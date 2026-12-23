(* TEST
   flags = "-extension laws";
   expect;
 *)

assume_safe_ 42
[%%expect{|
Line 1, characters 0-15:
1 | assume_safe_ 42
    ^^^^^^^^^^^^^^^
Error: The extension "proofs" is disabled and cannot be used
|}]
;;

proven_safe_ 42
[%%expect{|
Line 1, characters 0-15:
1 | proven_safe_ 42
    ^^^^^^^^^^^^^^^
Error: The extension "proofs" is disabled and cannot be used
|}]
;;
