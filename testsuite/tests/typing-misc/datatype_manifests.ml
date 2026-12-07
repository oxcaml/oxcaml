(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type t = int * int = { foo : string }
[%%expect.error {|
Line 1, characters 0-37:
1 | type t = int * int = { foo : string }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "int * int"
|}]
[%%expect.type {|
|}];;

let f (x : int * int) = (x : t)
[%%expect.error {|
Line 1, characters 29-30:
1 | let f (x : int * int) = (x : t)
                                 ^
Error: Unbound type constructor "t"
|}]
[%%expect.type {|
|}];;
