(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type t = A of {mutable x: int};;
fun (A r) -> r.x <- 42;;
[%%expect.type {|
- : t -> unit
|}];;

(* Check that mutability is blocked for inline records on private types *)
type t = private A of {mutable x: int};;
fun (A r) -> r.x <- 42;;
[%%expect.error {|
Line 1, characters 15-16:
1 | fun (A r) -> r.x <- 42;;
                   ^
Error: Cannot assign field "x" of the private type "t.A"
|}]
[%%expect.type {|
|}];;
