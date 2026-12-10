(* TEST
   oxpect;
*)

(* This test showcases the various denominations used in type clash errors *)

let f (x : < m : float >) = print_int x#m

[%%expect.error {|
File "_", line 1, characters 38-41:
Error: The method call x#m has type float
       but an expression was expected of type int
|}]
[%%expect.type {|
|}]

type r = { f : float }

let f (x : r) = print_int x.f

[%%expect.error {|
File "_", line 1, characters 26-29:
Error: The field access x.f has type float
       but an expression was expected of type int
|}]
[%%expect.type {|
|}]

type v = Cons

let _ = print_int Cons

[%%expect.error {|
File "_", line 1, characters 18-22:
Error: The constructor Cons has type v but an expression was expected of type
         int
|}]
[%%expect.type {|
|}]

let _ = print_int `Cons

[%%expect.error {|
File "_", line 1, characters 18-23:
Error: The constructor `Cons has type [> `Cons ]
       but an expression was expected of type int
|}]
[%%expect.type {|
|}]

let v = 0.
let _ = print_int v

[%%expect.error {|
File "_", line 1, characters 18-19:
Error: The value v has type float but an expression was expected of type int
|}]
[%%expect.type {|
|}]

let _ = print_int 0.

[%%expect.error {|
File "_", line 1, characters 18-20:
Error: The constant 0. has type float but an expression was expected of type
         int
|}]
[%%expect.type {|
|}]

let _ = print_int "foo"

[%%expect.error {|
File "_", line 1, characters 18-23:
Error: This constant has type string but an expression was expected of type
         int
|}]
[%%expect.type {|
|}]

let _ : int = while false do () done

[%%expect.error {|
File "_", line 1, characters 14-36:
Error: This while expression has type unit
       but an expression was expected of type int
|}]
[%%expect.type {|
|}]

let _ : int = for _ = 1 to 2 do () done

[%%expect.error {|
File "_", line 1, characters 14-39:
Error: This for expression has type unit
       but an expression was expected of type int
|}]
[%%expect.type {|
|}]
