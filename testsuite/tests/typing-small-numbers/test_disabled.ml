(* TEST
 flags = "-no-extension small_numbers";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Boxed float32 *)

type t = float32;;
[%%expect.error {|
Line 1, characters 9-16:
1 | type t = float32;;
             ^^^^^^^
Error: Unbound type constructor "float32"
Hint:              Did you mean "float", "float32x4" or "float32x8"?
|}]
[%%expect.type {|
|}];;

let _ = 1.0s;;
[%%expect.error {|
Line 1, characters 8-12:
1 | let _ = 1.0s;;
            ^^^^
Error: Found 32-bit float literal 1.0s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 1.s;;
[%%expect.error {|
Line 1, characters 8-11:
1 | let _ = 1.s;;
            ^^^
Error: Found 32-bit float literal 1.s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 1e10s;;
[%%expect.error {|
Line 1, characters 8-13:
1 | let _ = 1e10s;;
            ^^^^^
Error: Found 32-bit float literal 1e10s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 1e+1s;;
[%%expect.error {|
Line 1, characters 8-13:
1 | let _ = 1e+1s;;
            ^^^^^
Error: Found 32-bit float literal 1e+1s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 1e-1s;;
[%%expect.error {|
Line 1, characters 8-13:
1 | let _ = 1e-1s;;
            ^^^^^
Error: Found 32-bit float literal 1e-1s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 0x111.000s;;
[%%expect.error {|
Line 1, characters 8-18:
1 | let _ = 0x111.000s;;
            ^^^^^^^^^^
Error: Found 32-bit float literal 0x111.000s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 0x1.4p+0s;;
[%%expect.error {|
Line 1, characters 8-17:
1 | let _ = 0x1.4p+0s;;
            ^^^^^^^^^
Error: Found 32-bit float literal 0x1.4p+0s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 0xf.ffffffffffff8p+1020s;;
[%%expect.error {|
Line 1, characters 8-32:
1 | let _ = 0xf.ffffffffffff8p+1020s;;
            ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Found 32-bit float literal 0xf.ffffffffffff8p+1020s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 0x8p-972s;;
[%%expect.error {|
Line 1, characters 8-17:
1 | let _ = 0x8p-972s;;
            ^^^^^^^^^
Error: Found 32-bit float literal 0x8p-972s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 0xc.d5e6fp+1_24s;;
[%%expect.error {|
Line 1, characters 8-24:
1 | let _ = 0xc.d5e6fp+1_24s;;
            ^^^^^^^^^^^^^^^^
Error: Found 32-bit float literal 0xc.d5e6fp+1_24s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () =
  match 0.0s with
  | _ -> ()
;;
[%%expect.error {|
Line 2, characters 8-12:
2 |   match 0.0s with
            ^^^^
Error: Found 32-bit float literal 0.0s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

(* Unboxed float32 *)

type t = float32_u;;
[%%expect.error {|
Line 1, characters 9-18:
1 | type t = float32_u;;
             ^^^^^^^^^
Error: Unbound type constructor "float32_u"
Hint:              Did you mean "float32x4" or "float32x8"?
|}]
[%%expect.type {|
|}];;

let () = ignore #1.0s;;
[%%expect.error {|
Line 1, characters 16-21:
1 | let () = ignore #1.0s;;
                    ^^^^^
Error: Found 32-bit float literal #1.0s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #1.s;;
[%%expect.error {|
Line 1, characters 16-20:
1 | let () = ignore #1.s;;
                    ^^^^
Error: Found 32-bit float literal #1.s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #1e10s;;
[%%expect.error {|
Line 1, characters 16-22:
1 | let () = ignore #1e10s;;
                    ^^^^^^
Error: Found 32-bit float literal #1e10s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #1e+1s;;
[%%expect.error {|
Line 1, characters 16-22:
1 | let () = ignore #1e+1s;;
                    ^^^^^^
Error: Found 32-bit float literal #1e+1s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #1e-1s;;
[%%expect.error {|
Line 1, characters 16-22:
1 | let () = ignore #1e-1s;;
                    ^^^^^^
Error: Found 32-bit float literal #1e-1s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #0x111.000s;;
[%%expect.error {|
Line 1, characters 16-27:
1 | let () = ignore #0x111.000s;;
                    ^^^^^^^^^^^
Error: Found 32-bit float literal #0x111.000s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #0x1.4p+0s;;
[%%expect.error {|
Line 1, characters 16-26:
1 | let () = ignore #0x1.4p+0s;;
                    ^^^^^^^^^^
Error: Found 32-bit float literal #0x1.4p+0s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #0xf.ffffffffffff8p+1020s;;
[%%expect.error {|
Line 1, characters 16-41:
1 | let () = ignore #0xf.ffffffffffff8p+1020s;;
                    ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Found 32-bit float literal #0xf.ffffffffffff8p+1020s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #0x8p-972s;;
[%%expect.error {|
Line 1, characters 16-26:
1 | let () = ignore #0x8p-972s;;
                    ^^^^^^^^^^
Error: Found 32-bit float literal #0x8p-972s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () = ignore #0xc.d5e6fp+1_24s;;
[%%expect.error {|
Line 1, characters 16-33:
1 | let () = ignore #0xc.d5e6fp+1_24s;;
                    ^^^^^^^^^^^^^^^^^
Error: Found 32-bit float literal #0xc.d5e6fp+1_24s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let () =
  match #0.0s with
  | _ -> ()
;;
[%%expect.error {|
Line 2, characters 8-13:
2 |   match #0.0s with
            ^^^^^
Error: Found 32-bit float literal #0.0s, but float32 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

type t = char#;;
[%%expect.type {|
type t = char#
|}];;

type t = int8;;
[%%expect.error {|
Line 1, characters 9-13:
1 | type t = int8;;
             ^^^^
Error: Unbound type constructor "int8"
Hint:              Did you mean "int"?
|}]
[%%expect.type {|
|}];;

type t = int16;;
[%%expect.error {|
Line 1, characters 9-14:
1 | type t = int16;;
             ^^^^^
Error: Unbound type constructor "int16"
Hint:              Did you mean "int", "int16x8", "int32", "int64" or "int8x16"?
|}]
[%%expect.type {|
|}];;

type t = uint8_u;;
[%%expect.error {|
Line 1, characters 9-16:
1 | type t = uint8_u;;
             ^^^^^^^
Error: Unbound type constructor "uint8_u"
Hint:              Did you mean "int32_u" or "int64_u"?
|}]
[%%expect.type {|
|}];;

type t = uint16_u;;
[%%expect.error {|
Line 1, characters 9-17:
1 | type t = uint16_u;;
             ^^^^^^^^
Error: Unbound type constructor "uint16_u"
Hint:              Did you mean "int16x8", "int32_u" or "int64_u"?
|}]
[%%expect.type {|
|}];;

type t = uint32_u;;
[%%expect.error {|
Line 1, characters 9-17:
1 | type t = uint32_u;;
             ^^^^^^^^
Error: Unbound type constructor "uint32_u"
Hint:              Did you mean "int32_u"?
|}]
[%%expect.type {|
|}];;

type t = uint64_u;;
[%%expect.error {|
Line 1, characters 9-17:
1 | type t = uint64_u;;
             ^^^^^^^^
Error: Unbound type constructor "uint64_u"
Hint:              Did you mean "int64_u"?
|}]
[%%expect.type {|
|}];;

type t = unativeint_u;;
[%%expect.error {|
Line 1, characters 9-21:
1 | type t = unativeint_u;;
             ^^^^^^^^^^^^
Error: Unbound type constructor "unativeint_u"
Hint:              Did you mean "nativeint_u"?
|}]
[%%expect.type {|
|}];;

let f () = #'a';;
[%%expect.error {|
Line 1, characters 11-15:
1 | let f () = #'a';;
               ^^^^
Error: Found untagged char literal #'a', but char# is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;


let _ = 1s;;
[%%expect.error {|
Line 1, characters 8-10:
1 | let _ = 1s;;
            ^^
Error: Found 8-bit int literal 1s, but int8 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = 1S;;
[%%expect.error {|
Line 1, characters 8-10:
1 | let _ = 1S;;
            ^^
Error: Found 16-bit int literal 1S, but int16 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = #1s;;
[%%expect.error {|
Line 1, characters 8-11:
1 | let _ = #1s;;
            ^^^
Error: Found 8-bit int literal #1s, but int8 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;

let _ = #1S;;
[%%expect.error {|
Line 1, characters 8-11:
1 | let _ = #1S;;
            ^^^
Error: Found 16-bit int literal #1S, but int16 is not enabled. You must enable -extension small_numbers to use this feature.
|}]
[%%expect.type {|
|}];;
