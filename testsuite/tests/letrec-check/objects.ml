(* TEST
 oxpect;
*)

class c = object end
let rec x = fun () -> new c;;
[%%expect.type {|
val x : unit -> c
|}];;

class c _ = object end
let rec x = new c x;;
[%%expect.error {|
File "_", line 1, characters 12-19:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = y#m and y = object method m = () end;;
[%%expect.error {|
File "_", line 1, characters 12-15:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = (object method m _ = () end)#m x;;
[%%expect.error {|
File "_", line 1, characters 12-44:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = object val mutable v = 0 method m = v <- y end and y = 1;;
[%%expect.error {|
File "_", line 1, characters 12-58:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = object method m = x end;;
[%%expect.error {|
File "_", line 1, characters 12-35:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = object method m = ignore x end;;
[%%expect.error {|
File "_", line 1, characters 12-42:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;
