(* TEST
 oxpect.type;
*)

(* Locations count lines from 1 within each item, as the expect tool does:
   the first line of an item is line 1. *)

let a : string = 1
[%%expect.error {|
File "_", line 1, characters 17-18:
Error: The constant 1 has type int but an expression was expected of type
         string
|}]

let b =
  let c : string = 2 in c
[%%expect.error {|
File "_", line 2, characters 19-20:
Error: The constant 2 has type int but an expression was expected of type
         string
|}]
[%%expect.warn {|
File "_", line 2, characters 6-7:
Warning 26 [unused-var]: unused variable c.
|}]

let d : string =
  3
[%%expect.error {|
File "_", line 2, characters 2-3:
Error: The constant 3 has type int but an expression was expected of type
         string
|}]

let e : string = 4 +
  5
[%%expect.error {|
File "_", lines 1-2, characters 17-3:
Error: This expression has type int but an expression was expected of type
         string
|}]
