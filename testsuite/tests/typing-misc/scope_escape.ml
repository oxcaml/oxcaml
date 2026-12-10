(* TEST
 oxpect;
*)

let x = ref []
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression, '_weak1 list ref,
       contains the non-generalizable type variable(s): '_weak1.
       (see manual section 6.1.2)
|}]
module M = struct type t let _ = (x : t list ref) end;;
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: The value x has type 'a list ref
       but an expression was expected of type t list ref
       The type constructor t would escape its scope
|}]
[%%expect.type {|
|}]
