(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type t1 = A
type t2 = A

[%%expect.type {|
type t1 = A
type t2 = A
|}]

let f x = match (x :> t1) with
  | A -> 1

[%%expect.type {|
val f : t1 -> int
|}]
