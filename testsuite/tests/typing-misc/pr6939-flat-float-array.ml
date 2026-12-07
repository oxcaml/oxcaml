(* TEST
 flat-float-array;
 oxpect;
*)

let rec x = [| x |]; 1.;;
[%%expect.warn {|
File "_", line 1, characters 12-19:
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.error {|
File "_", line 1, characters 12-23:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = let u = [|y|] in 10. and y = 1.;;
[%%expect.error {|
File "_", line 1, characters 12-32:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.warn {|
File "_", line 1, characters 16-17:
Warning 26 [unused-var]: unused variable u.
|}]
[%%expect.type {|
|}];;
