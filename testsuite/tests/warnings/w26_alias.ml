(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
type t =
  { x : int
  ; y : int
  }

let sum ({ x; y } as t) = x + y

[%%expect.warn {|
Line 6, characters 21-22:
6 | let sum ({ x; y } as t) = x + y
                         ^
Warning 26 [unused-var]: unused variable "t".
|}]
[%%expect.type {|
type t = { x : int; y : int; }
val sum : t -> int
|}]
