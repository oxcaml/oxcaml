(* TEST
 flat-float-array;
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let rec x = [| x |]; 1.;;
[%%expect.warn {|
Line 1, characters 12-19:
1 | let rec x = [| x |]; 1.;;
                ^^^^^^^
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.error {|
Line 1, characters 12-23:
1 | let rec x = [| x |]; 1.;;
                ^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

let rec x = let u = [|y|] in 10. and y = 1.;;
[%%expect.error {|
Line 1, characters 12-32:
1 | let rec x = let u = [|y|] in 10. and y = 1.;;
                ^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.warn {|
Line 1, characters 16-17:
1 | let rec x = let u = [|y|] in 10. and y = 1.;;
                    ^
Warning 26 [unused-var]: unused variable "u".
|}]
[%%expect.type {|
|}];;
