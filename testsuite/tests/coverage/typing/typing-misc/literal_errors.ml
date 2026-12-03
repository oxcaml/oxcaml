(* TEST
 flags = "-extension small_numbers";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/literal_errors.ml, an expect test. *)

(* Integer literals that don't fit in their type are rejected, as are
   literals with a suffix that names no type. *)

let x = 2147483648l
[%%expect.error {|
File "_", line 1, characters 8-19:
Error: Integer literal exceeds the range of representable integers of type int32
|}]


let x = 9223372036854775808L
[%%expect.error {|
File "_", line 1, characters 8-28:
Error: Integer literal exceeds the range of representable integers of type int64
|}]


let x = 0x10000000000000000n
[%%expect.error {|
File "_", line 1, characters 8-28:
Error: Integer literal exceeds the range of representable integers of type nativeint
|}]


let x = 4611686018427387904
[%%expect.error {|
File "_", line 1, characters 8-27:
Error: Integer literal exceeds the range of representable integers of type int
|}]


let x = 1g
[%%expect.error {|
File "_", line 1, characters 8-10:
Error: Unknown modifier g for literal 1g
|}]


let x = 1.5g
[%%expect.error {|
File "_", line 1, characters 8-12:
Error: Unknown modifier g for literal 1.5g
|}]


(* The same for unboxed literals. *)

let x = #128s
[%%expect.error {|
File "_", line 1, characters 8-13:
Error: Integer literal exceeds the range of representable integers of type int8#
|}]


let x = #32768S
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Integer literal exceeds the range of representable integers of type int16#
|}]


let x = #2147483648l
[%%expect.error {|
File "_", line 1, characters 8-20:
Error: Integer literal exceeds the range of representable integers of type int32_u
|}]


let x = #9223372036854775808L
[%%expect.error {|
File "_", line 1, characters 8-29:
Error: Integer literal exceeds the range of representable integers of type int64_u
|}]


let x = #0x10000000000000000n
[%%expect.error {|
File "_", line 1, characters 8-29:
Error: Integer literal exceeds the range of representable integers of type nativeint_u
|}]


let x = #4611686018427387904m
[%%expect.error {|
File "_", line 1, characters 8-29:
Error: Integer literal exceeds the range of representable integers of type int#
|}]


let x = #1g
[%%expect.error {|
File "_", line 1, characters 8-11:
Error: Unknown modifier g for literal #1g
|}]


let x = #1.5g
[%%expect.error {|
File "_", line 1, characters 8-13:
Error: Unknown modifier g for literal #1.5g
|}]


let x : float32 = 1
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: The constant 1 has type int but an expression was expected of type
         float32
Hint: Did you mean 1s?
|}]

