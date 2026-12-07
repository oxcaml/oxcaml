(* TEST
 flags = "-strict-sequence";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"];;

if 3 then ();;

[%%expect.error {|
Line 1, characters 3-4:
1 | if 3 then ();;
       ^
Error: The constant "3" has type "int" but an expression was expected of type
         "bool"
       because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

fun b -> if true then (print_int b) else (if b then ());;

[%%expect.error {|
Line 1, characters 45-46:
1 | fun b -> if true then (print_int b) else (if b then ());;
                                                 ^
Error: The value "b" has type "int" but an expression was expected of type "
       bool" because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

(* Left-to-right bias is still there: if we swap the branches, the new error
   message does not show up because of propagation order. *)
fun b -> if true then (if b then ()) else (print_int b);;

[%%expect.error {|
Line 1, characters 53-54:
1 | fun b -> if true then (if b then ()) else (print_int b);;
                                                         ^
Error: The value "b" has type "bool" but an expression was expected of type "int"
|}]
[%%expect.type {|
|}];;

if (let x = 3 in x) then ();;

[%%expect.error {|
Line 1, characters 17-18:
1 | if (let x = 3 in x) then ();;
                     ^
Error: The value "x" has type "int" but an expression was expected of type "
       bool" because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

if (if true then 3 else 4) then ();;

[%%expect.error {|
Line 1, characters 17-18:
1 | if (if true then 3 else 4) then ();;
                     ^
Error: The constant "3" has type "int" but an expression was expected of type
         "bool"
       because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

if true then 3;;

[%%expect.error {|
Line 1, characters 13-14:
1 | if true then 3;;
                 ^
Error: The constant "3" has type "int" but an expression was expected of type
         "unit"
       because it is in the result of a conditional with no else branch
|}]
[%%expect.type {|
|}];;

if (fun x -> x) then ();;

[%%expect.error {|
Line 1, characters 3-15:
1 | if (fun x -> x) then ();;
       ^^^^^^^^^^^^
Error: This expression should not be a function, the expected type is "
       bool" because it is in the condition of an if-statement
|}]
[%%expect.type {|
|}];;

while 42 do () done;;

[%%expect.error {|
Line 1, characters 6-8:
1 | while 42 do () done;;
          ^^
Error: The constant "42" has type "int" but an expression was expected of type
         "bool"
       because it is in the condition of a while-loop
|}]
[%%expect.type {|
|}];;

(* -strict-sequence is required for this test to fail, otherwise only a warning
   is produced *)
while true do (if true then 3 else 4) done;;

[%%expect.error {|
Line 1, characters 14-37:
1 | while true do (if true then 3 else 4) done;;
                  ^^^^^^^^^^^^^^^^^^^^^^^
Error: This "if-then-else" expression has type "int"
       but an expression was expected of type "unit"
       because it is in the body of a while-loop
|}]
[%%expect.type {|
|}];;

for i = 3. to 4 do () done;;

[%%expect.error {|
Line 1, characters 8-10:
1 | for i = 3. to 4 do () done;;
            ^^
Error: The constant "3." has type "float" but an expression was expected of type
         "int"
       because it is in a for-loop start index
|}]
[%%expect.type {|
|}];;

for i = 3 to 4. do () done;;

[%%expect.error {|
Line 1, characters 13-15:
1 | for i = 3 to 4. do () done;;
                 ^^
Error: The constant "4." has type "float" but an expression was expected of type
         "int"
       because it is in a for-loop stop index
|}]
[%%expect.type {|
|}];;

(* -strict-sequence is required for this test to fail, otherwise only a warning
   is produced *)
for i = 0 to 0 do (if true then 3 else 4) done;;

[%%expect.error {|
Line 1, characters 18-41:
1 | for i = 0 to 0 do (if true then 3 else 4) done;;
                      ^^^^^^^^^^^^^^^^^^^^^^^
Error: This "if-then-else" expression has type "int"
       but an expression was expected of type "unit"
       because it is in the body of a for-loop
|}]
[%%expect.type {|
|}];;

assert 12;;

[%%expect.error {|
Line 1, characters 7-9:
1 | assert 12;;
           ^^
Error: The constant "12" has type "int" but an expression was expected of type
         "bool"
       because it is in the condition of an assertion
|}]
[%%expect.type {|
|}];;

(* -strict-sequence is also required for this test to fail *)
(let x = 3 in x+1); ();;

[%%expect.error {|
Line 1, characters 0-18:
1 | (let x = 3 in x+1); ();;
    ^^^^^^^^^^^^^^^^^^
Error: This expression has type "int" but an expression was expected of type
         "unit"
       because it is in the left-hand side of a sequence
|}]
[%%expect.type {|
|}];;

let ordered_list_with x y =
  if x <= y then [x;y]
  else if x > y then [y;x]

[%%expect.error {|
Line 3, characters 22-26:
3 |   else if x > y then [y;x]
                          ^^^^
Error: This variant expression is expected to have type "unit"
       because it is in the result of a conditional with no else branch
       There is no constructor "::" within type "unit"
|}]
[%%expect.type {|
|}];;

(function
  | y when y + 1 -> ()
  | _ -> ());;

[%%expect.error {|
Line 2, characters 11-16:
2 |   | y when y + 1 -> ()
               ^^^^^
Error: This expression has type "int" but an expression was expected of type
         "bool"
       because it is in a when-guard
|}]
[%%expect.type {|
|}];;

(* #10106 *)
if false then (match () with () -> true);;
[%%expect.error {|
Line 1, characters 35-39:
1 | if false then (match () with () -> true);;
                                       ^^^^
Error: This variant expression is expected to have type "unit"
       because it is in the result of a conditional with no else branch
       There is no constructor "true" within type "unit"
|}]
[%%expect.type {|
|}]
