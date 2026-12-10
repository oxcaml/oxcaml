(* TEST
 flags = "-strict-sequence";
 oxpect;
*)

if 3 then ();;

[%%expect.error {|
File "_", line 1, characters 3-4:
Error: The constant 3 has type int but an expression was expected of type
         bool
       because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

fun b -> if true then (print_int b) else (if b then ());;

[%%expect.error {|
File "_", line 1, characters 45-46:
Error: The value b has type int but an expression was expected of type 
       bool because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

(* Left-to-right bias is still there: if we swap the branches, the new error
   message does not show up because of propagation order. *)
fun b -> if true then (if b then ()) else (print_int b);;

[%%expect.error {|
File "_", line 1, characters 53-54:
Error: The value b has type bool but an expression was expected of type int
|}]
[%%expect.type {|
|}];;

if (let x = 3 in x) then ();;

[%%expect.error {|
File "_", line 1, characters 17-18:
Error: The value x has type int but an expression was expected of type 
       bool because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

if (if true then 3 else 4) then ();;

[%%expect.error {|
File "_", line 1, characters 17-18:
Error: The constant 3 has type int but an expression was expected of type
         bool
       because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

if true then 3;;

[%%expect.error {|
File "_", line 1, characters 13-14:
Error: The constant 3 has type int but an expression was expected of type
         unit
       because it is in the result of a conditional with no else branch
|}]
[%%expect.type {|
|}];;

if (fun x -> x) then ();;

[%%expect.error {|
File "_", line 1, characters 3-15:
Error: This expression should not be a function, the expected type is 
       bool because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

while 42 do () done;;

[%%expect.error {|
File "_", line 1, characters 6-8:
Error: The constant 42 has type int but an expression was expected of type
         bool
       because it is in the condition of a while-loop
|}]
[%%expect.type {|
|}];;

(* -strict-sequence is required for this test to fail, otherwise only a warning
   is produced *)
while true do (if true then 3 else 4) done;;

[%%expect.error {|
File "_", line 1, characters 14-37:
Error: This if-then-else expression has type int
       but an expression was expected of type unit
       because it is in the body of a while-loop
|}]
[%%expect.type {|
|}];;

for i = 3. to 4 do () done;;

[%%expect.error {|
File "_", line 1, characters 8-10:
Error: The constant 3. has type float but an expression was expected of type
         int
       because it is in a for-loop start index
|}]
[%%expect.type {|
|}];;

for i = 3 to 4. do () done;;

[%%expect.error {|
File "_", line 1, characters 13-15:
Error: The constant 4. has type float but an expression was expected of type
         int
       because it is in a for-loop stop index
|}]
[%%expect.type {|
|}];;

(* -strict-sequence is required for this test to fail, otherwise only a warning
   is produced *)
for i = 0 to 0 do (if true then 3 else 4) done;;

[%%expect.error {|
File "_", line 1, characters 18-41:
Error: This if-then-else expression has type int
       but an expression was expected of type unit
       because it is in the body of a for-loop
|}]
[%%expect.type {|
|}];;

assert 12;;

[%%expect.error {|
File "_", line 1, characters 7-9:
Error: The constant 12 has type int but an expression was expected of type
         bool
       because it is in the condition of an assertion
|}]
[%%expect.type {|
|}];;

(* -strict-sequence is also required for this test to fail *)
(let x = 3 in x+1); ();;

[%%expect.error {|
File "_", line 1, characters 0-18:
Error: This expression has type int but an expression was expected of type
         unit
       because it is in the left-hand side of a sequence
|}]
[%%expect.type {|
|}];;

let ordered_list_with x y =
  if x <= y then [x;y]
  else if x > y then [y;x]

[%%expect.error {|
File "_", line 2, characters 22-26:
Error: This variant expression is expected to have type unit
       because it is in the result of a conditional with no else branch
       There is no constructor :: within type unit
|}]
[%%expect.type {|
|}];;

(function
  | y when y + 1 -> ()
  | _ -> ());;

[%%expect.error {|
File "_", line 1, characters 11-16:
Error: This expression has type int but an expression was expected of type
         bool
       because it is in a when-guard
|}]
[%%expect.type {|
|}];;

(* #10106 *)
if false then (match () with () -> true);;
[%%expect.error {|
File "_", line 1, characters 35-39:
Error: This variant expression is expected to have type unit
       because it is in the result of a conditional with no else branch
       There is no constructor true within type unit
|}]
[%%expect.type {|
|}]
