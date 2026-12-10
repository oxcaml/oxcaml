(* TEST
 oxpect;
*)

let f (x: #M.foo) = 0;;
[%%expect.error {|
File "_", line 1, characters 11-12:
Error: Unbound module M
|}]
[%%expect.type {|
|}];;
