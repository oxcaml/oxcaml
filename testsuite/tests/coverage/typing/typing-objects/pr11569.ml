(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/pr11569.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

class ['a] c = object constraint 'a = int method m (x: bool #c) = () end
[%%expect.error {|
File "_", line 1, characters 0-72:
Error: The class type #c is used with parameter(s) bool ,
       whereas the class type definition constrains those parameters to be
       int 
|}]



class c = object method m (x: #c) = int_of_string x#m end
[%%expect.error {|
File "_", line 1, characters 0-57:
Error: The abbreviation #c expands to type < m : 'a -> int; .. >
       but is used with type < m : string; .. > as 'a
|}]


