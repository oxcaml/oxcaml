(* TEST
 include stdlib_upstream_compatible;
 {
   flags = "-extension comprehensions";
   oxpect;
 }
*)

open Stdlib_upstream_compatible
[%%expect.error {|
File "_", line 1, characters 5-31:
Error: Unbound module Stdlib_upstream_compatible
|}]

(* Unboxed types are banned in comprehensions: The output array must contain
   things of layout value, as must any arrays you iterate over. *)

let unbox_array x = [| Float_u.of_float a for a in x |]
[%%expect.error {|
File "_", line 1, characters 23-30:
Error: Unbound module Float_u
Hint:    Did you mean Float?
|}]
[%%expect.warn {|
File "_", line 1, characters 46-47:
Warning 26 [unused-var]: unused variable a.
|}]
[%%expect.type {|
|}]

let box_array x = [| Float_u.to_float a for a in x |]
[%%expect.error {|
File "_", line 1, characters 21-28:
Error: Unbound module Float_u
Hint:    Did you mean Float?
|}]
[%%expect.warn {|
File "_", line 1, characters 44-45:
Warning 26 [unused-var]: unused variable a.
|}]
[%%expect.type {|
|}]

(* Although [list] takes an [any] parameter, list comprehensions require value
   elements, just as array comprehensions do. *)
let unbox_list x = [ Float_u.of_float a for a in x ]
[%%expect.error {|
File "_", line 1, characters 21-28:
Error: Unbound module Float_u
Hint:    Did you mean Float?
|}]
[%%expect.warn {|
File "_", line 1, characters 44-45:
Warning 26 [unused-var]: unused variable a.
|}]
[%%expect.type {|
|}]

let box_list x = [ Float_u.to_float a for a in x ]
[%%expect.error {|
File "_", line 1, characters 19-26:
Error: Unbound module Float_u
Hint:    Did you mean Float?
|}]
[%%expect.warn {|
File "_", line 1, characters 42-43:
Warning 26 [unused-var]: unused variable a.
|}]
[%%expect.type {|
|}]
