(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type t = A of {mutable x: int};;
fun (A r) -> r.x <- 42;;
[%%expect.type {|
type t = A of { mutable x : int; }
- : t -> unit
|}];;

(* Check that mutability is blocked for inline records on private types *)
type t = private A of {mutable x: int};;
fun (A r) -> r.x <- 42;;
[%%expect.error {|
Line 2, characters 15-16:
2 | fun (A r) -> r.x <- 42;;
                   ^
Error: Cannot assign field "x" of the private type "t.A"
|}]
[%%expect.type {|
type t = private A of { mutable x : int; }
|}];;
