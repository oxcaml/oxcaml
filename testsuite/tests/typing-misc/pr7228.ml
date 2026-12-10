(* TEST
 oxpect;
*)

type t = A of {mutable x: int};;
fun (A r) -> r.x <- 42;;
[%%expect.type {|
- : t -> unit
|}];;

(* Check that mutability is blocked for inline records on private types *)
type t = private A of {mutable x: int};;
fun (A r) -> r.x <- 42;;
[%%expect.error {|
File "_", line 1, characters 15-16:
Error: Cannot assign field x of the private type t.A
|}]
[%%expect.type {|
|}];;
