(* TEST
 oxpect;
*)

type t = int * int = { foo : string }
[%%expect.error {|
File "_", line 1, characters 0-37:
Error: This variant or record definition does not match that of type
         int * int
|}]
[%%expect.type {|
|}];;

let f (x : int * int) = (x : t)
[%%expect.error {|
File "_", line 1, characters 29-30:
Error: Unbound type constructor t
|}]
[%%expect.type {|
|}];;
