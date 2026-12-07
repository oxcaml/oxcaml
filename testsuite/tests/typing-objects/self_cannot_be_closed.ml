(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
let is_empty (x : < >) = ();;
[%%expect.type {|
val is_empty : <  > -> unit
|}]

class c = object (self) method private foo = is_empty self end;;
[%%expect.error {|
Line 1, characters 54-58:
1 | class c = object (self) method private foo = is_empty self end;;
                                                          ^^^^
Error: The value "self" has type "< .. >" but an expression was expected of type
         "<  >"
       Self type cannot be unified with a closed object type
|}]
[%%expect.type {|
|}]
