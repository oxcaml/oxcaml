(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let x = ref []
module M = struct type t let _ = (x : t list ref) end;;
[%%expect.error {|
Line 4, characters 34-35:
4 | module M = struct type t let _ = (x : t list ref) end;;
                                      ^
Error: The value "x" has type "'weak1 list ref"
       but an expression was expected of type "t list ref"
       The type constructor "t" would escape its scope
|}]
[%%expect.type {|
val x : '_weak1 list ref
|}]
