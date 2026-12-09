(* TEST
oxpect;
*)

let rec g x = let x, y = f x in x + y
and f x = (0:int), (1.:float)
[%%expect.error {|
File "_", line 1, characters 36-37:
Error: The value y has type float but an expression was expected of type int
|}]
[%%expect.type {|
|}]
