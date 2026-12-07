(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let facto n =   (* missing [rec] *)
   if n = 0 then 1 else n * facto (n-1)

[%%expect.error {|
Line 2, characters 28-33:
2 |    if n = 0 then 1 else n * facto (n-1)
                                ^^^^^
Error: Unbound value "facto"
Hint: If this is a recursive definition,
you should add the "rec" keyword on line 1
|}]
[%%expect.type {|
|}];;

let x = 3 in
let f x = f x in
()

[%%expect.error {|
Line 2, characters 10-11:
2 | let f x = f x in
              ^
Error: Unbound value "f"
Hint: If this is a recursive definition,
you should add the "rec" keyword on line 2
|}]
[%%expect.warn {|
Line 1, characters 4-5:
1 | let x = 3 in
        ^
Warning 26 [unused-var]: unused variable "x".

Line 2, characters 4-5:
2 | let f x = f x in
        ^
Warning 26 [unused-var]: unused variable "f".
|}]
[%%expect.type {|
|}];;

let f x = if x < 0 then x else h (x-1)
and g x = if x < 0 then x else f (x-1)
and h x = if x < 0 then x else g (x-1)

[%%expect.error {|
Line 1, characters 31-32:
1 | let f x = if x < 0 then x else h (x-1)
                                   ^
Error: Unbound value "h"
Hint: If this is a recursive definition,
you should add the "rec" keyword on line 1
|}]
[%%expect.type {|
|}];;

let value1 = 3 in
let value2 = value2 (* typo: should be value1 *) + 1 in
()

[%%expect.error {|
Line 2, characters 13-19:
2 | let value2 = value2 (* typo: should be value1 *) + 1 in
                 ^^^^^^
Error: Unbound value "value2"
Hint:   Did you mean "value1"?
|}]
[%%expect.warn {|
Line 1, characters 4-10:
1 | let value1 = 3 in
        ^^^^^^
Warning 26 [unused-var]: unused variable "value1".

Line 2, characters 4-10:
2 | let value2 = value2 (* typo: should be value1 *) + 1 in
        ^^^^^^
Warning 26 [unused-var]: unused variable "value2".
|}]
[%%expect.type {|
|}];;

let foobar1 () = () in
let foobar2 () = foobar2 () (* typo? or missing "rec"? *) in
()

[%%expect.error {|
Line 2, characters 17-24:
2 | let foobar2 () = foobar2 () (* typo? or missing "rec"? *) in
                     ^^^^^^^
Error: Unbound value "foobar2"
Hint:   Did you mean "foobar1"?
Hint: If this is a recursive definition,
you should add the "rec" keyword on line 2
|}]
[%%expect.warn {|
Line 1, characters 4-11:
1 | let foobar1 () = () in
        ^^^^^^^
Warning 26 [unused-var]: unused variable "foobar1".

Line 2, characters 4-11:
2 | let foobar2 () = foobar2 () (* typo? or missing "rec"? *) in
        ^^^^^^^
Warning 26 [unused-var]: unused variable "foobar2".
|}]
[%%expect.type {|
|}];;
