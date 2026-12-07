(* TEST
 flags = "-no-extension simd";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type t = int8x16;;
[%%expect.error {|
Line 1, characters 9-16:
1 | type t = int8x16;;
             ^^^^^^^
Error: Unbound type constructor "int8x16"
Hint:              Did you mean "int16"?
|}]
[%%expect.type {|
|}];;

type t = int16x8;;
[%%expect.error {|
Line 1, characters 9-16:
1 | type t = int16x8;;
             ^^^^^^^
Error: Unbound type constructor "int16x8"
Hint:              Did you mean "int16"?
|}]
[%%expect.type {|
|}];;

type t = int32x4;;
[%%expect.error {|
Line 1, characters 9-16:
1 | type t = int32x4;;
             ^^^^^^^
Error: Unbound type constructor "int32x4"
Hint:              Did you mean "int32" or "int32_u"?
|}]
[%%expect.type {|
|}];;

type t = int64x2;;
[%%expect.error {|
Line 1, characters 9-16:
1 | type t = int64x2;;
             ^^^^^^^
Error: Unbound type constructor "int64x2"
Hint:              Did you mean "int64" or "int64_u"?
|}]
[%%expect.type {|
|}];;

type t = float32x4;;
[%%expect.error {|
Line 1, characters 9-18:
1 | type t = float32x4;;
             ^^^^^^^^^
Error: Unbound type constructor "float32x4"
Hint:              Did you mean "float32" or "float32_u"?
|}]
[%%expect.type {|
|}];;

type t = float64x2;;
[%%expect.error {|
Line 1, characters 9-18:
1 | type t = float64x2;;
             ^^^^^^^^^
Error: Unbound type constructor "float64x2"
Hint:              Did you mean "float32"?
|}]
[%%expect.type {|
|}];;

type t = mask;;
[%%expect.error {|
Line 1, characters 9-13:
1 | type t = mask;;
             ^^^^
Error: Unbound type constructor "mask"
|}]
[%%expect.type {|
|}];;
