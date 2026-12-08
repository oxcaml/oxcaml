(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* not really an application, since Obj.magic doesn't do anything *)
let f : 'a. 'a -> 'a = Obj.magic Fun.id
[%%expect.type {|
val f : 'a -> 'a
|}]


(* not a value, since it's actually an application *)
let g : 'a -> 'a = Obj.magic Fun.id Fun.id
[%%expect.type {|
val g : '_a -> '_a
|}]
