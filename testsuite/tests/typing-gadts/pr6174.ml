(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type _ t = C : ((('a -> 'o) -> 'o) -> ('b -> 'o) -> 'o) t
let f : type a o. ((a -> o) -> o) t -> (a -> o) -> o =
 fun C k -> k (fun x -> x);;
[%%expect.error {|
Line 2, characters 24-25:
2 |  fun C k -> k (fun x -> x);;
                            ^
Error: The value "x" has type "$0" but an expression was expected of type "$1" = "o"
|}]
[%%expect.type {|
|}];;
