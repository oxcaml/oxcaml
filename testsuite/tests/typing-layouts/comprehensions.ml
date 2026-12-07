(* TEST
 include stdlib_upstream_compatible;
 {
   flags = "-extension comprehensions";
   oxpect;
 }
*)
[@@@oxpect.stop_after "typing"]

open Stdlib_upstream_compatible

(* Unboxed types are banned in comprehensions: The output array must contain
   things of layout value, as must any arrays you iterate over. *)

let unbox_array x = [| Float_u.of_float a for a in x |]
[%%expect.error {|
Line 8, characters 23-41:
8 | let unbox_array x = [| Float_u.of_float a for a in x |]
                           ^^^^^^^^^^^^^^^^^^
Error: This expression has type "Stdlib_upstream_compatible.Float_u.t" = "float#"
       but an expression was expected of type "('a : value_or_null)"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because it's the element type of array comprehension.
|}]

let box_array x = [| Float_u.to_float a for a in x |]
[%%expect.error {|
Line 1, characters 38-39:
1 | let box_array x = [| Float_u.to_float a for a in x |]
                                          ^
Error: The value "a" has type "('a : value_or_null)"
       but an expression was expected of type
         "Stdlib_upstream_compatible.Float_u.t" = "float#"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because it's the element type of an array that is iterated over in a comprehension.
|}]

(* Although [list] takes an [any] parameter, list comprehensions require value
   elements, just as array comprehensions do. *)
let unbox_list x = [ Float_u.of_float a for a in x ]
[%%expect.error {|
Line 1, characters 21-39:
1 | let unbox_list x = [ Float_u.of_float a for a in x ]
                         ^^^^^^^^^^^^^^^^^^
Error: This expression has type "Stdlib_upstream_compatible.Float_u.t" = "float#"
       but an expression was expected of type "('a : value_or_null)"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because it's the element type of a list comprehension.
|}]

let box_list x = [ Float_u.to_float a for a in x ]
[%%expect.error {|
Line 1, characters 36-37:
1 | let box_list x = [ Float_u.to_float a for a in x ]
                                        ^
Error: The value "a" has type "('a : value)"
       but an expression was expected of type
         "Stdlib_upstream_compatible.Float_u.t" = "float#"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because it's the element type of a list that is iterated over in a comprehension.
|}]
