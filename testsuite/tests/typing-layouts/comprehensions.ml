(* TEST
 include stdlib_upstream_compatible;
 {
   flags = "-extension comprehensions";
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

open Stdlib_upstream_compatible
[%%expect.error {|
Line 1, characters 5-31:
1 | open Stdlib_upstream_compatible
         ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Unbound module "Stdlib_upstream_compatible"
|}]

(* Unboxed types are banned in comprehensions: The output array must contain
   things of layout value, as must any arrays you iterate over. *)

let unbox_array x = [| Float_u.of_float a for a in x |]
[%%expect.error {|
Line 1, characters 23-30:
1 | let unbox_array x = [| Float_u.of_float a for a in x |]
                           ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]
[%%expect.warn {|
Line 1, characters 46-47:
1 | let unbox_array x = [| Float_u.of_float a for a in x |]
                                                  ^
Warning 26 [unused-var]: unused variable "a".
|}]
[%%expect.type {|
|}]

let box_array x = [| Float_u.to_float a for a in x |]
[%%expect.error {|
Line 1, characters 21-28:
1 | let box_array x = [| Float_u.to_float a for a in x |]
                         ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]
[%%expect.warn {|
Line 1, characters 44-45:
1 | let box_array x = [| Float_u.to_float a for a in x |]
                                                ^
Warning 26 [unused-var]: unused variable "a".
|}]
[%%expect.type {|
|}]

(* Although [list] takes an [any] parameter, list comprehensions require value
   elements, just as array comprehensions do. *)
let unbox_list x = [ Float_u.of_float a for a in x ]
[%%expect.error {|
Line 1, characters 21-28:
1 | let unbox_list x = [ Float_u.of_float a for a in x ]
                         ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]
[%%expect.warn {|
Line 1, characters 44-45:
1 | let unbox_list x = [ Float_u.of_float a for a in x ]
                                                ^
Warning 26 [unused-var]: unused variable "a".
|}]
[%%expect.type {|
|}]

let box_list x = [ Float_u.to_float a for a in x ]
[%%expect.error {|
Line 1, characters 19-26:
1 | let box_list x = [ Float_u.to_float a for a in x ]
                       ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]
[%%expect.warn {|
Line 1, characters 42-43:
1 | let box_list x = [ Float_u.to_float a for a in x ]
                                              ^
Warning 26 [unused-var]: unused variable "a".
|}]
[%%expect.type {|
|}]
