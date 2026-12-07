(* TEST
   flags += "-dsource";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]
let x = ~x:1, ~y:2
[%%expect.type {|

val x : x:int * y:int
|}]

(* Attribute should prevent punning *)
let z = 5
let y = ~z, ~z':z, ~z1:(z [@attr])
[%%expect.type {|
val z : int
val y : z:int * z':int * z1:int
|}]

let (~x:x0, ~s, ~(y:int), ..) : x:int * s:string * y:int * string =
   ~x: 1, ~s: "a", ~y: 2, "ignore me"
[%%expect.type {|
val x0 : int
val s : string
val y : int
|}]
