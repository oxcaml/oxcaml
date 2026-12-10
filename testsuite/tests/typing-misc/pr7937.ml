(* TEST
 oxpect;
*)

type 'a r = [< `X of int & 'a ] as 'a

let f: 'a. 'a r -> 'a r = fun x -> true;;
[%%expect.error {|
File "_", line 1, characters 35-39:
Error: The constructor true has type bool
       but an expression was expected of type ([< `X of int & 'a ] as 'a) r
|}]
[%%expect.type {|
|}]

let g: 'a. 'a r -> 'a r = fun x -> { contents = 0 };;
[%%expect.error {|
File "_", line 1, characters 35-51:
Error: This expression has type int ref
       but an expression was expected of type ([< `X of int & 'a ] as 'a) r
|}]
[%%expect.type {|
|}]

let h: 'a. 'a r -> _ = function true | false -> ();;
[%%expect.error {|
File "_", line 1, characters 32-36:
Error: This pattern should not be a boolean literal, the expected type is
       ([< `X of int & 'a ] as 'a) r
|}]
[%%expect.type {|
|}]


let i: 'a. 'a r -> _ = function { contents = 0 } -> ();;
[%%expect.error {|
File "_", line 1, characters 32-48:
Error: This pattern should not be a record, the expected type is
       ([< `X of int & 'a ] as 'a) r
|}]
[%%expect.type {|
|}]
