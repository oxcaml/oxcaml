(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let f (x: #M.foo) = 0;;
[%%expect.error {|
Line 3, characters 11-12:
3 | let f (x: #M.foo) = 0;;
               ^
Error: Unbound module "M"
|}]
[%%expect.type {|

|}];;
