(* TEST
 oxpect;
*)

let f a b c = a + b + c

let _ : int = Obj.magic f None None None

[%%expect.type {|
- : int
|}]

external cmp : 'a -> 'b = "%compare"

[%%expect.type {|
external cmp : 'a -> 'b = "%compare"
|}]

external apply : 'a -> 'b = "%apply"

[%%expect.error {|
File "_", line 1, characters 0-36:
Error: Wrong arity for builtin primitive %apply
|}]
[%%expect.type {|
external apply : 'a -> 'b = "%apply"
|}]
