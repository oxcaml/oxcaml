(* TEST
 flags = "-strict-sequence";
 oxpect;
*)

(* From testsuite/tests/typing-core-bugs/type_expected_explanation.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

if (fun x -> x) then ()
[%%expect.error {|
File "_", line 1, characters 3-15:
Error: This expression should not be a function, the expected type is 
       bool because it is in the condition of an if-statement
|}];;

;;

while 42 do () done
[%%expect.error {|
File "_", line 1, characters 6-8:
Error: The constant 42 has type int but an expression was expected of type
         bool
       because it is in the condition of a while-loop
|}];;

;;

(* -strict-sequence is required for this test to fail, otherwise only a warning
   is produced *)
while true do (if true then 3 else 4) done
[%%expect.error {|
File "_", line 1, characters 14-37:
Error: This if-then-else expression has type int
       but an expression was expected of type unit
       because it is in the body of a while-loop
|}];;

;;

for i = 3. to 4 do () done
[%%expect.error {|
File "_", line 1, characters 8-10:
Error: The constant 3. has type float but an expression was expected of type
         int
       because it is in a for-loop start index
|}];;

;;

for i = 3 to 4. do () done
[%%expect.error {|
File "_", line 1, characters 13-15:
Error: The constant 4. has type float but an expression was expected of type
         int
       because it is in a for-loop stop index
|}];;

;;

assert 12
[%%expect.error {|
File "_", line 1, characters 7-9:
Error: The constant 12 has type int but an expression was expected of type
         bool
       because it is in the condition of an assertion
|}];;

;;

let ordered_list_with x y =
  if x <= y then [x;y]
  else if x > y then [y;x]
[%%expect.error {|
File "_", line 2, characters 22-26:
Error: This variant expression is expected to have type unit
       because it is in the result of a conditional with no else branch
       There is no constructor :: within type unit
|}]

;;

(function
  | y when y + 1 -> ()
  | _ -> ())
[%%expect.error {|
File "_", line 1, characters 11-16:
Error: This expression has type int but an expression was expected of type
         bool
       because it is in a when-guard
|}];;

;;
