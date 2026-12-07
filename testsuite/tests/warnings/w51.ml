(* TEST
 flags = "-w +A-70";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let rec fact = function
  | 1 -> 1
  | n -> n * (fact [@tailcall]) (n-1)
;;
[%%expect.warn {|
Line 3, characters 8-12:
3 | let rec fact = function
            ^^^^
Warning 32 [unused-value-declaration]: unused value "fact".
|}]
[%%expect.type {|

val fact : int -> int
|}]

let rec fact = function
  | 1 -> 1
  | n -> n * (fact [@tailcall true]) (n-1)
;;
[%%expect.warn {|
Line 1, characters 8-12:
1 | let rec fact = function
            ^^^^
Warning 32 [unused-value-declaration]: unused value "fact".
|}]
[%%expect.type {|
val fact : int -> int
|}]

let rec fact = function
  | 1 -> 1
  | n -> n * (fact [@tailcall false]) (n-1)
;;
[%%expect.type {|
val fact : int -> int
|}]

let rec fact_tail acc = function
  | 1 -> acc
  | n -> (fact_tail [@tailcall]) (n * acc) (n - 1)
;;
[%%expect.warn {|
Line 1, characters 8-17:
1 | let rec fact_tail acc = function
            ^^^^^^^^^
Warning 32 [unused-value-declaration]: unused value "fact_tail".
|}]
[%%expect.type {|
val fact_tail : int -> (int -> int) @ local
|}]

let rec fact_tail acc = function
  | 1 -> acc
  | n -> (fact_tail [@tailcall true]) (n * acc) (n - 1)
;;
[%%expect.warn {|
Line 1, characters 8-17:
1 | let rec fact_tail acc = function
            ^^^^^^^^^
Warning 32 [unused-value-declaration]: unused value "fact_tail".
|}]
[%%expect.type {|
val fact_tail : int -> (int -> int) @ local
|}]

let rec fact_tail acc = function
  | 1 -> acc
  | n -> (fact_tail [@tailcall false]) (n * acc) (n - 1)
;;
[%%expect.type {|
val fact_tail : int -> int -> int
|}]


(* explicitly test the "invalid payload" case *)
let rec test x = (test[@tailcall foobar]) x;;
[%%expect.type {|
val test : 'a -> 'b
|}]
