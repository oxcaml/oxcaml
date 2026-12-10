(* TEST
 oxpect;
*)
type t =
  { x : int
  ; y : int
  }

let sum ({ x; y } as t) = x + y

[%%expect.warn {|
File "_", line 1, characters 21-22:
Warning 26 [unused-var]: unused variable t.
|}]
[%%expect.type {|
val sum : t -> int
|}]
