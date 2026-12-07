(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let f (x: #M.foo) = 0;;
[%%expect.error {|
Line 1, characters 11-12:
1 | let f (x: #M.foo) = 0;;
               ^
Error: Unbound module "M"
|}]
[%%expect.type {|
|}];;
