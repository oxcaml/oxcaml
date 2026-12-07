(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let f a b c = a + b + c

let _ : int = Obj.magic f None None None
[%%expect.type {|

|}]

external cmp : 'a -> 'b = "%compare"
[%%expect.type {|
external cmp : 'a -> 'b = "%compare"
|}]

external apply : 'a -> 'b = "%apply"
[%%expect.type {|
external apply : 'a -> 'b = "%apply"
|}]
