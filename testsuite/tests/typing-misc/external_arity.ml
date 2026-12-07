(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let f a b c = a + b + c

let _ : int = Obj.magic f None None None

[%%expect.type {|
val f : int -> int -> int -> int
- : int
|}]

external cmp : 'a -> 'b = "%compare"

[%%expect.type {|
external cmp : 'a -> 'b = "%compare"
|}]

external apply : 'a -> 'b = "%apply"

[%%expect.error {|
Line 1, characters 0-36:
1 | external apply : 'a -> 'b = "%apply"
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Wrong arity for builtin primitive "%apply"
|}]
[%%expect.type {|
external apply : 'a -> 'b = "%apply"
|}]
