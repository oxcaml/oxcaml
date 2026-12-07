(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(*************************)
(* Float64 layout errors *)

(* Primitive *)
let f (x: float#): ('a : value) = x
[%%expect.error {|
Line 7, characters 34-35:
7 | let f (x: float#): ('a : value) = x
                                      ^
Error: The value "x" has type "float#" but an expression was expected of type
         "('a : value)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the annotation on the type variable 'a.
|}]
[%%expect.type {|

|}];;
