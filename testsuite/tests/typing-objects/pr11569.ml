(* TEST
 oxpect;
*)

class ['a] c = object constraint 'a = int method m (x: bool #c) = () end;;

[%%expect.error {|
File "_", line 1, characters 0-72:
Error: The class type #c is used with parameter(s) bool ,
       whereas the class type definition constrains those parameters to be
       int 
|}]
[%%expect.type {|
|}]

class ['a, 'b] c = object constraint 'a = int method m (x: (bool, 'b) #c) = () end;;

[%%expect.error {|
File "_", line 1, characters 0-82:
Error: The class type #c is used with parameter(s) (bool, 'b) ,
       whereas the class type definition constrains those parameters to be
       (int, 'b) 
|}]
[%%expect.type {|
|}]

class c = object method m (x: #c) = int_of_string x#m end;;

[%%expect.error {|
File "_", line 1, characters 0-57:
Error: The abbreviation #c expands to type < m : 'a -> int; .. >
       but is used with type < m : string; .. > as 'a
|}]
[%%expect.type {|
|}]
