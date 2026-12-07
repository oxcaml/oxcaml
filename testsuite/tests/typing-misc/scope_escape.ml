(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let x = ref []
[%%expect.error {|
Line 1, characters 4-5:
1 | let x = ref []
        ^
Error: The type of this expression, "'_weak1 list ref",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]
module M = struct type t let _ = (x : t list ref) end;;
[%%expect.error {|
Line 1, characters 34-35:
1 | module M = struct type t let _ = (x : t list ref) end;;
                                      ^
Error: The value "x" has type "'a list ref"
       but an expression was expected of type "t list ref"
       The type constructor "t" would escape its scope
|}]
[%%expect.type {|
|}]
