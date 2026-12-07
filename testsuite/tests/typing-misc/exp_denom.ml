(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* This test showcases the various denominations used in type clash errors *)

let f (x : < m : float >) = print_int x#m

[%%expect.error {|
Line 1, characters 38-41:
1 | let f (x : < m : float >) = print_int x#m
                                          ^^^
Error: The method call "x#m" has type "float"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]

type r = { f : float }

let f (x : r) = print_int x.f

[%%expect.error {|
Line 3, characters 26-29:
3 | let f (x : r) = print_int x.f
                              ^^^
Error: The field access "x.f" has type "float"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
type r = { f : float; }
|}]

type v = Cons

let _ = print_int Cons

[%%expect.error {|
Line 3, characters 18-22:
3 | let _ = print_int Cons
                      ^^^^
Error: The constructor "Cons" has type "v" but an expression was expected of type
         "int"
|}]
[%%expect.type {|
type v = Cons
|}]

let _ = print_int `Cons

[%%expect.error {|
Line 1, characters 18-23:
1 | let _ = print_int `Cons
                      ^^^^^
Error: The constructor "`Cons" has type "[> `Cons ]"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]

let v = 0.
let _ = print_int v

[%%expect.error {|
Line 2, characters 18-19:
2 | let _ = print_int v
                      ^
Error: The value "v" has type "float" but an expression was expected of type "int"
|}]
[%%expect.type {|
val v : float
|}]

let _ = print_int 0.

[%%expect.error {|
Line 1, characters 18-20:
1 | let _ = print_int 0.
                      ^^
Error: The constant "0." has type "float" but an expression was expected of type
         "int"
|}]
[%%expect.type {|
|}]

let _ = print_int "foo"

[%%expect.error {|
Line 1, characters 18-23:
1 | let _ = print_int "foo"
                      ^^^^^
Error: This constant has type "string" but an expression was expected of type
         "int"
|}]
[%%expect.type {|
|}]

let _ : int = while false do () done

[%%expect.error {|
Line 1, characters 14-36:
1 | let _ : int = while false do () done
                  ^^^^^^^^^^^^^^^^^^^^^^
Error: This "while" expression has type "unit"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]

let _ : int = for _ = 1 to 2 do () done

[%%expect.error {|
Line 1, characters 14-39:
1 | let _ : int = for _ = 1 to 2 do () done
                  ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This "for" expression has type "unit"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]
