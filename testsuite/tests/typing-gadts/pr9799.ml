(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type 'a t =
  | A: [`a|`z] t
  | B: [`b|`z] t
;;
[%%expect.type {|

type 'a t = A : [ `a | `z ] t | B : [ `b | `z ] t
|}];;

let fn: type a. a t -> a -> int = fun x y ->
  match (x, y) with
  | (A, `a)
  | (B, `b) -> 0
  | (A, `z)
  | (B, `z) -> 1
;;
[%%expect.type {|
val fn : 'a t -> 'a -> int
|}];;
