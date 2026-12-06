(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-core-bugs/const_int_hint.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let _ = Int32.(add 1 2l)
[%%expect.error {|
File "_", line 1, characters 19-20:
Error: The constant 1 has type int but an expression was expected of type
         int32
Hint: Did you mean 1l?
|}]


let _ : int32 * nativeint = 42l, 43
[%%expect.error {|
File "_", line 1, characters 33-35:
Error: The constant 43 has type int but an expression was expected of type
         nativeint
Hint: Did you mean 43n?
|}]


let _ = min 6L 7
[%%expect.error {|
File "_", line 1, characters 15-16:
Error: The constant 7 has type int but an expression was expected of type
         int64
Hint: Did you mean 7L?
|}]


