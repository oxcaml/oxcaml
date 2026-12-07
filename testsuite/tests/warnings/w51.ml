(* TEST
 flags = "-w +A-70";
 oxpect;
*)

let rec fact = function
  | 1 -> 1
  | n -> n * (fact [@tailcall]) (n-1)
;;
[%%expect.warn {|
File "_", line 1, characters 8-12:
Warning 32 [unused-value-declaration]: unused value fact.
File "_", line 2, characters 13-37:
Warning 51 [wrong-tailcall-expectation]: expected tailcall
|}]
[%%expect.type {|
val fact : int -> int
|}]

let rec fact = function
  | 1 -> 1
  | n -> n * (fact [@tailcall true]) (n-1)
;;
[%%expect.warn {|
File "_", line 1, characters 8-12:
Warning 32 [unused-value-declaration]: unused value fact.
File "_", line 2, characters 13-42:
Warning 51 [wrong-tailcall-expectation]: expected tailcall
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
File "_", line 1, characters 8-17:
Warning 32 [unused-value-declaration]: unused value fact_tail.
|}]
[%%expect.type {|
val fact_tail : int -> (int -> int) @ local
|}]

let rec fact_tail acc = function
  | 1 -> acc
  | n -> (fact_tail [@tailcall true]) (n * acc) (n - 1)
;;
[%%expect.warn {|
File "_", line 1, characters 8-17:
Warning 32 [unused-value-declaration]: unused value fact_tail.
|}]
[%%expect.type {|
val fact_tail : int -> (int -> int) @ local
|}]

let rec fact_tail acc = function
  | 1 -> acc
  | n -> (fact_tail [@tailcall false]) (n * acc) (n - 1)
;;
[%%expect.warn {|
File "_", line 2, characters 9-56:
Warning 51 [wrong-tailcall-expectation]: expected non-tailcall
|}]
[%%expect.type {|
val fact_tail : int -> int -> int
|}]


(* explicitly test the "invalid payload" case *)
let rec test x = (test[@tailcall foobar]) x;;
[%%expect.warn {|
File "_", line 1, characters 24-32:
Warning 47 [attribute-payload]: illegal payload for attribute tailcall.
  Only an optional boolean literal is supported.
|}]
[%%expect.type {|
val test : 'a -> 'b
|}]
