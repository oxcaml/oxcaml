(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let _ = Int32.(add 1 2l);;
[%%expect.error {|
Line 1, characters 19-20:
1 | let _ = Int32.(add 1 2l);;
                       ^
Error: The constant "1" has type "int" but an expression was expected of type
         "int32"
Hint: Did you mean "1l"?
|}]
[%%expect.type {|
|}]

let _ : int32 * int32 = 42l, 43;;
[%%expect.error {|
Line 1, characters 29-31:
1 | let _ : int32 * int32 = 42l, 43;;
                                 ^^
Error: The constant "43" has type "int" but an expression was expected of type
         "int32"
Hint: Did you mean "43l"?
|}]
[%%expect.type {|
|}]

let _ : int32 * nativeint = 42l, 43;;
[%%expect.error {|
Line 1, characters 33-35:
1 | let _ : int32 * nativeint = 42l, 43;;
                                     ^^
Error: The constant "43" has type "int" but an expression was expected of type
         "nativeint"
Hint: Did you mean "43n"?
|}]
[%%expect.type {|
|}]

let _ = min 6L 7;;
[%%expect.error {|
Line 1, characters 15-16:
1 | let _ = min 6L 7;;
                   ^
Error: The constant "7" has type "int" but an expression was expected of type
         "int64"
Hint: Did you mean "7L"?
|}]
[%%expect.type {|
|}]

let _ : float = 123;;
[%%expect.error {|
Line 1, characters 16-19:
1 | let _ : float = 123;;
                    ^^^
Error: The constant "123" has type "int" but an expression was expected of type
         "float"
Hint: Did you mean "123."?
|}]
[%%expect.type {|
|}]

(* no hint *)
let x = 0
let _ = Int32.(add x 2l);;
[%%expect.error {|
Line 2, characters 19-20:
2 | let _ = Int32.(add x 2l);;
                       ^
Error: The value "x" has type "int" but an expression was expected of type "int32"
|}]
[%%expect.type {|
val x : int
|}]

(* pattern *)
let _ : int32 -> int32 = function
  | 0 -> 0l
  | x -> x
[%%expect.error {|
Line 2, characters 4-5:
2 |   | 0 -> 0l
        ^
Error: This pattern matches values of type "int"
       but a pattern was expected which matches values of type "int32"
Hint: Did you mean "0l"?
|}]
[%%expect.type {|
|}]

let _ : int64 -> int64 = function
  | 1L | 2 -> 3L
  | x -> x;;
[%%expect.error {|
Line 2, characters 9-10:
2 |   | 1L | 2 -> 3L
             ^
Error: This pattern matches values of type "int"
       but a pattern was expected which matches values of type "int64"
Hint: Did you mean "2L"?
|}]
[%%expect.type {|
|}]

(* symmetric *)
let _ : int32 = 1L;;
[%%expect.error {|
Line 1, characters 16-18:
1 | let _ : int32 = 1L;;
                    ^^
Error: The constant "1L" has type "int64" but an expression was expected of type
         "int32"
Hint: Did you mean "1l"?
|}]
[%%expect.type {|
|}]
let _ : float = 1L;;
[%%expect.error {|
Line 1, characters 16-18:
1 | let _ : float = 1L;;
                    ^^
Error: The constant "1L" has type "int64" but an expression was expected of type
         "float"
Hint: Did you mean "1."?
|}]
[%%expect.type {|
|}]
let _ : int64 = 1n;;
[%%expect.error {|
Line 1, characters 16-18:
1 | let _ : int64 = 1n;;
                    ^^
Error: The constant "1n" has type "nativeint"
       but an expression was expected of type "int64"
Hint: Did you mean "1L"?
|}]
[%%expect.type {|
|}]
let _ : nativeint = 1l;;
[%%expect.error {|
Line 1, characters 20-22:
1 | let _ : nativeint = 1l;;
                        ^^
Error: The constant "1l" has type "int32" but an expression was expected of type
         "nativeint"
Hint: Did you mean "1n"?
|}]
[%%expect.type {|
|}]

(* not implemented *)
let _ : int64 = 0.;;
[%%expect.error {|
Line 1, characters 16-18:
1 | let _ : int64 = 0.;;
                    ^^
Error: The constant "0." has type "float" but an expression was expected of type
         "int64"
|}]
[%%expect.type {|
|}]
let _ : int = 1L;;
[%%expect.error {|
Line 1, characters 14-16:
1 | let _ : int = 1L;;
                  ^^
Error: The constant "1L" has type "int64" but an expression was expected of type
         "int"
|}]
[%%expect.type {|
|}]

(* Check that the hint preserves formatting of int, int32, int64 and nativeint
   literals in decimal, hexadecimal, octal and binary notation *)
let _ : int64 = min 0L 1_000;;
[%%expect.error {|
Line 1, characters 23-28:
1 | let _ : int64 = min 0L 1_000;;
                           ^^^^^
Error: The constant "1_000" has type "int" but an expression was expected of type
         "int64"
Hint: Did you mean "1_000L"?
|}]
[%%expect.type {|
|}]
let _ : nativeint * nativeint = 0n, 0xAA_BBL;;
[%%expect.error {|
Line 1, characters 36-44:
1 | let _ : nativeint * nativeint = 0n, 0xAA_BBL;;
                                        ^^^^^^^^
Error: The constant "0xAA_BBL" has type "int64"
       but an expression was expected of type "nativeint"
Hint: Did you mean "0xAA_BBn"?
|}]
[%%expect.type {|
|}]
let _ : int32 -> int32 = function
  | 1l | 0o2_345 -> 3l
  | x -> x;;
[%%expect.error {|
Line 2, characters 9-16:
2 |   | 1l | 0o2_345 -> 3l
             ^^^^^^^
Error: This pattern matches values of type "int"
       but a pattern was expected which matches values of type "int32"
Hint: Did you mean "0o2_345l"?
|}]
[%%expect.type {|
|}]
let _ : int32 -> int32 = fun x -> match x with
  | 1l | 0b1000_1101 -> 3l
  | x -> x;;
[%%expect.error {|
Line 2, characters 9-20:
2 |   | 1l | 0b1000_1101 -> 3l
             ^^^^^^^^^^^
Error: This pattern matches values of type "int"
       but a pattern was expected which matches values of type "int32"
Hint: Did you mean "0b1000_1101l"?
|}]
[%%expect.type {|
|}]
type t1 = {mutable f1: int32};; let _ = fun x -> x.f1 <- 1_000n;;
[%%expect.error {|
Line 1, characters 57-63:
1 | type t1 = {mutable f1: int32};; let _ = fun x -> x.f1 <- 1_000n;;
                                                             ^^^^^^
Error: The constant "1_000n" has type "nativeint"
       but an expression was expected of type "int32"
Hint: Did you mean "1_000l"?
|}]
[%%expect.type {|
type t1 = { mutable f1 : int32; }
|}]
