(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type (_,_) eq = Refl : ('a,'a) eq;;
[%%expect.type {|

type (_, _) eq = Refl : ('a, 'a) eq
|}]

(* Both should fail *)
let f (type a b) (w1 : (a, b -> b) eq) (w2 : (a, int -> int) eq) (g : a) =
   let Refl = w1 in let Refl = w2 in g 3;;
[%%expect.type {|
val f : ('a, 'b -> 'b) eq -> (('a, int -> int) eq -> 'a -> 'b) @ local
|}]
let f (type a b) (w1 : (a, b -> b) eq) (w2 : (a, int -> int) eq) (g : a) =
   let Refl = w2 in let Refl = w1 in g 3;;
[%%expect.type {|
val f : ('a, 'b -> 'b) eq -> (('a, int -> int) eq -> 'a -> int) @ local
|}]

(* Ok *)
let f (type a b) (w1 : (a, b -> b) eq) (w2 : (a, int -> int) eq) (g : a) : b =
   let Refl = w2 in let Refl = w1 in g 3;;
[%%expect.type {|
val f : ('a, 'b -> 'b) eq -> ('a, int -> int) eq -> 'a -> 'b
|}]
