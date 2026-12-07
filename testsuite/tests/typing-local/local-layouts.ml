(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let foo _t (type a) = exclave_ 1
let bar _t (type a : value) = exclave_ 2

[%%expect.type {|
val foo : 'a -> int @ local
val bar : 'a -> int @ local
|}]
