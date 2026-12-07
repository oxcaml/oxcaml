(* TEST
   flags += "-dsource";
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]
let x = ~x:1, ~y:2
[%%expect.dump {|

let x = (~x:1, ~y:2);;
|}]
[%%expect.type {|
val x : x:int * y:int
|}]

(* Attribute should prevent punning *)
let z = 5
[%%expect.dump {|

let z = 5;;
|}]
let y = ~z, ~z':z, ~z1:(z [@attr])
[%%expect.dump {|

let y = (~z, ~z':z, ~z1:((z)[@attr ]));;
|}]
[%%expect.type {|
val y : z:int * z':int * z1:int
|}]

let (~x:x0, ~s, ~(y:int), ..) : x:int * s:string * y:int * string =
   ~x: 1, ~s: "a", ~y: 2, "ignore me"
[%%expect.dump {|

let (~x:x0, ~s, ~y:(y : int), ..) : (x:int * s:string * y:int * string) =
  (~x:1, ~s:"a", ~y:2, "ignore me");;
|}]
[%%expect.type {|
val x0 : int
val s : string
val y : int
|}]
