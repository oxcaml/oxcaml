(* TEST
 oxpect;
*)

let f a b c = a + b + c

let _ : int = Obj.magic f None None None
[%%expect.type {|

|}]

external cmp : 'a -> 'b = "%compare"
[%%expect.error {|
Line 1, characters 0-36:
1 | external cmp : 'a -> 'b = "%compare"
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Wrong arity for builtin primitive "%compare"
|}]

external apply : 'a -> 'b = "%apply"
[%%expect.error {|
Line 1, characters 0-36:
1 | external apply : 'a -> 'b = "%apply"
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Wrong arity for builtin primitive "%apply"
|}]
