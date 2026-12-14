(* TEST
 include stdlib_upstream_compatible;
 include stdlib_stable;
 flags = "-extension layouts_beta";
 {
   expect;
 }{
   expect.opt;
 }
*)

(*****************************************)
(* Prelude: Functions on unboxed floats. *)

module Float_u = Stdlib_upstream_compatible.Float_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Int_u = Stdlib_stable.Int_u
module Char_u = Stdlib_stable.Char_u
module Float32_u = Stdlib_stable.Float32_u

external box_uint64_u : uint64_u -> int64 = "%box_int64"
external tag_uint8_u : uint8_u -> int = "%tag_int8"

let test_float s f =
  Format.printf "%s: %f\n" s (Float_u.to_float f); Format.print_flush ()
let test_float32 s f =
  Format.printf "%s: %f\n" s (Float32_u.to_float f |> Float_u.to_float);
  Format.print_flush ()
let test_int32 s f =
  Format.printf "%s: %ld\n" s (Int32_u.to_int32 f); Format.print_flush ()
let test_int64 s f =
  Format.printf "%s: %Ld\n" s (Int64_u.to_int64 f); Format.print_flush ()
let test_uint64 s f =
  Format.printf "%s: %Lu\n" s (box_uint64_u f); Format.print_flush ()
let test_uint8 s f =
  Format.printf "%s: %d\n" s (tag_uint8_u f land 255); Format.print_flush ()
let test_nativeint s f =
  Format.printf "%s: %s\n" s (Nativeint_u.to_string f); Format.print_flush ()
let test_int s f =
  Format.printf "%s: %d\n" s (Int_u.to_int f); Format.print_flush ()
let test_char s f =
  Format.printf "%s: %C\n" s (Char_u.to_char f); Format.print_flush ()

[%%expect{|
module Float_u = Stdlib_upstream_compatible.Float_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Int_u = Stdlib_stable.Int_u
module Char_u = Stdlib_stable.Char_u
module Float32_u = Stdlib_stable.Float32_u
external box_uint64_u : uint64_u -> int64 = "%box_int64"
external tag_uint8_u : uint8_u -> int = "%tag_int8"
val test_float : string -> Float_u.t -> unit = <fun>
val test_float32 : string -> Float32_u.t -> unit = <fun>
val test_int32 : string -> Int32_u.t -> unit = <fun>
val test_int64 : string -> Int64_u.t -> unit = <fun>
val test_uint64 : string -> uint64_u -> unit = <fun>
val test_uint8 : string -> uint8_u -> unit = <fun>
val test_nativeint : string -> Nativeint_u.t -> unit = <fun>
val test_int : string -> int# -> unit = <fun>
val test_char : string -> char# -> unit = <fun>
|}]

(*****************************************)
(* Expressions *)

let () = test_float "e" #2.718281828459045

[%%expect{|
e: 2.718282
|}]

let () = test_float "negative_one_half" (-#0.5)
[%%expect{|
negative_one_half: -0.500000
|}]

let () = test_float "negative_one_half" (- #0.5)
[%%expect{|
negative_one_half: -0.500000
|}]

let () = test_float "negative_one_half" (-.#0.5)
[%%expect{|
negative_one_half: -0.500000
|}]

let () = test_float "negative_one_half" (-. #0.5)
[%%expect{|
negative_one_half: -0.500000
|}]

let () = test_float "positive_one_dot" (+#1.)
[%%expect{|
positive_one_dot: 1.000000
|}]

let () = test_float "positive_one_dot" (+ #1.)
[%%expect{|
positive_one_dot: 1.000000
|}]

let () = test_float "positive_one_dot" (+.#1.)
[%%expect{|
positive_one_dot: 1.000000
|}]

let () = test_float "positive_one_dot" (+. #1.)
[%%expect{|
positive_one_dot: 1.000000
|}]

let () = test_float "one_billion" (#1e9)
[%%expect{|
one_billion: 1000000000.000000
|}]
let () = test_nativeint "zero" (#0n)
[%%expect{|
zero: 0
|}]
let () = test_int32 "positive_one" (+#1l)
[%%expect{|
positive_one: 1
|}]
let () = test_int32 "positive_one" (+ #1l)
[%%expect{|
positive_one: 1
|}]
let () = test_int64 "negative_one" (-#1L)
[%%expect{|
negative_one: -1
|}]
let () = test_int64 "negative_one" (- #1L)
[%%expect{|
negative_one: -1
|}]
let () = test_nativeint "two_fifty_five_in_hex" (#0xFFn)
[%%expect{|
two_fifty_five_in_hex: 255
|}]
let () = test_int32 "twenty_five_in_octal" (#0o31l)
[%%expect{|
twenty_five_in_octal: 25
|}]
let () = test_int64 "forty_two_in_binary" (#0b101010L)
[%%expect{|
forty_two_in_binary: 42
|}]

let () = test_float "one_twenty_seven_point_two_five_in_floating_hex" (#0x7f.4)
[%%expect{|
one_twenty_seven_point_two_five_in_floating_hex: 127.250000
|}]

let () = test_float "five_point_three_seven_five_in_floating_hexponent" (#0xa.cp-1)
[%%expect{|
five_point_three_seven_five_in_floating_hexponent: 5.375000
|}]

let () = test_float "unknown_floating_point_suffix" (#0.P)
[%%expect{|
Line 1, characters 52-58:
1 | let () = test_float "unknown_floating_point_suffix" (#0.P)
                                                        ^^^^^^
Error: Unknown modifier "P" for literal "#0.P"
|}]

let () = test_int32 "unknown_int_suffix" (#0g)
[%%expect{|
Line 1, characters 41-46:
1 | let () = test_int32 "unknown_int_suffix" (#0g)
                                             ^^^^^
Error: Unknown modifier "g" for literal "#0g"
|}]


let () = test_nativeint "invalid_nativeint" (#0x10000000000000000n)
[%%expect{|
Line 1, characters 44-67:
1 | let () = test_nativeint "invalid_nativeint" (#0x10000000000000000n)
                                                ^^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "nativeint_u"
|}]

let () = test_int64 "invalid_int64" (#0x10000000000000000L)
[%%expect{|
Line 1, characters 36-59:
1 | let () = test_int64 "invalid_int64" (#0x10000000000000000L)
                                        ^^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int64_u"
|}]

let () = test_int64 "max_int" (#9223372036854775807L)
[%%expect{|
max_int: 9223372036854775807
|}]

let () = test_int64 "max_int + 1" (#9223372036854775808L)
[%%expect{|
Line 1, characters 34-57:
1 | let () = test_int64 "max_int + 1" (#9223372036854775808L)
                                      ^^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int64_u"
|}]

let () = test_int64 "min_int" (-#9223372036854775808L)
[%%expect{|
min_int: -9223372036854775808
|}]

let () = test_int64 "min_int - 1" (-#9223372036854775809L)
[%%expect{|
Line 1, characters 34-58:
1 | let () = test_int64 "min_int - 1" (-#9223372036854775809L)
                                      ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int64_u"
|}]

let () = test_int32 "invalid_int32" (#0x100000000l)
[%%expect{|
Line 1, characters 36-51:
1 | let () = test_int32 "invalid_int32" (#0x100000000l)
                                        ^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int32_u"
|}]

let () = test_int32 "max_int" (#2147483647l)
[%%expect{|
max_int: 2147483647
|}]

let () = test_int32 "max_int + 1" (#2147483648l)
[%%expect{|
Line 1, characters 34-48:
1 | let () = test_int32 "max_int + 1" (#2147483648l)
                                      ^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int32_u"
|}]

let () = test_int32 "min_int" (-#2147483648l)
[%%expect{|
min_int: -2147483648
|}]

let () = test_int32 "min_int - 1" (-#2147483649l)
[%%expect{|
Line 1, characters 34-49:
1 | let () = test_int32 "min_int - 1" (-#2147483649l)
                                      ^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int32_u"
|}]

let () = test_int "invalid_int" (#0x8000000000000000m)
[%%expect{|
Line 1, characters 32-54:
1 | let () = test_int "invalid_int" (#0x8000000000000000m)
                                    ^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int#"
|}]

let () = test_int "max_int" (#4611686018427387903m)
[%%expect{|
max_int: 4611686018427387903
|}]

let () = test_int "max_int + 1" (#4611686018427387904m)
[%%expect{|
Line 1, characters 32-55:
1 | let () = test_int "max_int + 1" (#4611686018427387904m)
                                    ^^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int#"
|}]

let () = test_int "max_int + 2" (#4611686018427387905m)
[%%expect{|
Line 1, characters 32-55:
1 | let () = test_int "max_int + 2" (#4611686018427387905m)
                                    ^^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int#"
|}]

let () = test_int "min_int" (-#4611686018427387904m)
[%%expect{|
min_int: -4611686018427387904
|}]

let () = test_int "min_int - 1" (-#4611686018427387905m)
[%%expect{|
Line 1, characters 32-56:
1 | let () = test_int "min_int - 1" (-#4611686018427387905m)
                                    ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int#"
|}]

let () = test_char "untagged char" #'c'
[%%expect{|
untagged char: 'c'
|}]

let () = test_char "untagged octal char" #'\o000'
[%%expect{|
untagged octal char: '\000'
|}]

let () = test_char "untagged hex char" #'\xFF'
[%%expect{|
untagged hex char: '\255'
|}]

let () = test_char "untagged decimal char" #'\222'
[%%expect{|
untagged decimal char: '\222'
|}]

let () = test_int32 "type_directed_int32" 0
let () = test_int64 "type_directed_int64" 9223372036854775807
let () = test_nativeint "type_directed_nativeint" (-42)
let () = test_int "type_directed_int" 0xFF
let () = test_float "type_directed_float" 42.0
let () = test_float32 "type_directed_float32" (-43.0)
[%%expect{|
type_directed_int32: 0
type_directed_int64: 9223372036854775807
type_directed_nativeint: -42
type_directed_int: 255
type_directed_float: 42.000000
type_directed_float32: -43.000000
|}]

(* disambiguation works with type aliases *)
type i8 = int8#

let f (x : i8) = x;;

let _ = f 42;;
[%%expect{|
type i8 = int8#
val f : i8 -> i8 = <fun>
- : i8 = <abstr>
|}]

module I8 = struct type t = i8 end

let g (x : I8.t) = x;;

let _ = g 42;;
[%%expect{|
module I8 : sig type t = i8 end
val g : I8.t -> I8.t = <fun>
- : I8.t = <abstr>
|}]

(* disambiguation doesn't work with private/abstract type aliases *)
type b8 = private i8

let g (x : b8) = x;;

let _ = g 42;;
[%%expect{|
type b8 = private i8
val g : b8 -> b8 = <fun>
Line 5, characters 10-12:
5 | let _ = g 42;;
              ^^
Error: The constant "42" has type "int" but an expression was expected of type "b8"
|}]

module B8 : sig type t : bits8 end = I8

let g (x : B8.t) = x;;

let _ = g 42;;
[%%expect{|
module B8 : sig type t : bits8 end
val g : B8.t -> B8.t = <fun>
Line 5, characters 10-12:
5 | let _ = g 42;;
              ^^
Error: The constant "42" has type "int" but an expression was expected of type
         "B8.t"
|}]

(* disambiguation doesn't work with suffixes *)
let _ = f 42s;;
[%%expect{|
Line 1, characters 10-13:
1 | let _ = f 42s;;
              ^^^
Error: The constant "42s" has type "int8" but an expression was expected of type
         "i8" = "int8#"
|}]

let _ = f #42S;;
[%%expect{|
Line 1, characters 10-14:
1 | let _ = f #42S;;
              ^^^^
Error: This constant has type "int16#" but an expression was expected of type
         "i8" = "int8#"
|}]

(* overflow with disambiguated literals *)
let _ : int8 = 129;;
[%%expect{|
Line 1, characters 15-18:
1 | let _ : int8 = 129;;
                   ^^^
Error: Integer literal exceeds the range of representable integers of type "int8"
|}]

let _ : int8 = 0x7fff_ffff_ffff_ffff;;
[%%expect{|
Line 1, characters 15-36:
1 | let _ : int8 = 0x7fff_ffff_ffff_ffff;;
                   ^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int8"
|}]

let _ : int8 = -0x7fff_ffff_ffff_ffff;;
[%%expect{|
Line 1, characters 15-37:
1 | let _ : int8 = -0x7fff_ffff_ffff_ffff;;
                   ^^^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int8"
|}]

let _ : int8 = 0xff;;
let _ : int8 = -0xff;;
[%%expect{|
- : int8 = -1s
- : int8 = 1s
|}]

let _ : int16 = 0x1_0000;;
[%%expect{|
Line 1, characters 16-24:
1 | let _ : int16 = 0x1_0000;;
                    ^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int16"
|}]

let _ : int32 = 0o1_0000_0000_0000;;
[%%expect{|
Line 1, characters 16-34:
1 | let _ : int32 = 0o1_0000_0000_0000;;
                    ^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int32"
|}]

let _ : int8# = 129;;
[%%expect{|
Line 1, characters 16-19:
1 | let _ : int8# = 129;;
                    ^^^
Error: Integer literal exceeds the range of representable integers of type "int8#"
|}]

let _ : int16# = 0x1_0000;;
[%%expect{|
Line 1, characters 17-25:
1 | let _ : int16# = 0x1_0000;;
                     ^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int16#"
|}]

let _ : int32_u = 0o1_0000_0000_0000;;
[%%expect{|
Line 1, characters 18-36:
1 | let _ : int32_u = 0o1_0000_0000_0000;;
                      ^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "int32_u"
|}]

(* unsigned literals *)
let _ : uint8_u = 255;;
[%%expect{|
- : uint8_u = <abstr>
|}]

let _ : uint8_u = 0xff;;
[%%expect{|
- : uint8_u = <abstr>
|}]

let () = test_uint8 "char 'a'" 'a';;
let () = test_uint8 "char '\\210'" '\210';;
[%%expect{|
char 'a': 97
char '\210': 210
|}]

let _ : uint8_u = 0B1111_1111;;
[%%expect{|
- : uint8_u = <abstr>
|}]

let _ : uint8_u = 256;;
[%%expect{|
Line 1, characters 18-21:
1 | let _ : uint8_u = 256;;
                      ^^^
Error: Integer literal exceeds the range of representable integers of type "uint8_u"
|}]

let _ : uint8_u = 0b1_0000_0000;;
[%%expect{|
Line 1, characters 18-31:
1 | let _ : uint8_u = 0b1_0000_0000;;
                      ^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "uint8_u"
|}]


let _ : uint8_u = -1;;
[%%expect{|
Line 1, characters 18-20:
1 | let _ : uint8_u = -1;;
                      ^^
Error: Found signed literal, but expected a literal of type "uint8_u".
|}]

let _ : uint8_u = -0;;
[%%expect{|
Line 1, characters 18-20:
1 | let _ : uint8_u = -0;;
                      ^^
Error: Found signed literal, but expected a literal of type "uint8_u".
|}]

let _ : uint8_u = -0x42;;
[%%expect{|
Line 1, characters 18-23:
1 | let _ : uint8_u = -0x42;;
                      ^^^^^
Error: Found signed literal, but expected a literal of type "uint8_u".
|}]

let _ : uint16_u = 65535;;
[%%expect{|
- : uint16_u = <abstr>
|}]

let _ : uint16_u = 65536;;
[%%expect{|
Line 1, characters 19-24:
1 | let _ : uint16_u = 65536;;
                       ^^^^^
Error: Integer literal exceeds the range of representable integers of type "uint16_u"
|}]

let _ : uint32_u = 4294967295;;
[%%expect{|
- : uint32_u = <abstr>
|}]

let _ : uint32_u = 4294967296;;
[%%expect{|
Line 1, characters 19-29:
1 | let _ : uint32_u = 4294967296;;
                       ^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "uint32_u"
|}]

let () = test_uint64 "u64 max value" 18446744073709551615
[%%expect{|
u64 max value: 18446744073709551615
|}]

let _ : uint64_u = 18446744073709551616
[%%expect{|
Line 1, characters 19-39:
1 | let _ : uint64_u = 18446744073709551616
                       ^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "uint64_u"
|}]

let _ : unativeint_u = 18446744073709551615
[%%expect{|
- : unativeint_u = <abstr>
|}]

let _ : unativeint_u = 18446744073709551616
[%%expect{|
Line 1, characters 23-43:
1 | let _ : unativeint_u = 18446744073709551616
                           ^^^^^^^^^^^^^^^^^^^^
Error: Integer literal exceeds the range of representable integers of type "unativeint_u"
|}]

let _ : float32 = 42.
[%%expect{|
- : float32 = 42.s
|}]

let _ = [| #1.s; 2.; 3. |]
[%%expect{|
- : float32_u array = [|<abstr>; <abstr>; <abstr>|]
|}, Principal{|
Line 1, characters 17-19:
1 | let _ = [| #1.s; 2.; 3. |]
                     ^^
Warning 18 [not-principal]: this type-based float literal disambiguation is
  not principal.

Line 1, characters 21-23:
1 | let _ = [| #1.s; 2.; 3. |]
                         ^^
Warning 18 [not-principal]: this type-based float literal disambiguation is
  not principal.

- : float32_u array = [|<abstr>; <abstr>; <abstr>|]
|}]

(* extra testing to make sure unsigned literals are parsed correctly *)
external b8_repr_equal : uint8_u -> int8# -> bool = "%int8#_equal"
let _ = b8_repr_equal 255 (-#1s);;
let _ = b8_repr_equal 200 (-#56s);;
[%%expect{|
external b8_repr_equal : uint8_u -> int8# -> bool = "%int8#_equal"
- : bool = true
- : bool = true
|}]

(* ints can't disambiguate to floats *)
let _ : float32_u = 42
[%%expect{|
Line 1, characters 20-22:
1 | let _ : float32_u = 42
                        ^^
Error: The constant "42" has type "int" but an expression was expected of type
         "float32_u"
|}]

(* no disambiguation with prefixes/suffixes *)
let _ : float32_u = 42.s
[%%expect{|
Line 1, characters 20-24:
1 | let _ : float32_u = 42.s
                        ^^^^
Error: The constant "42.s" has type "float32"
       but an expression was expected of type "float32_u"
|}]

let _ : float32_u = #42.
[%%expect{|
Line 1, characters 20-24:
1 | let _ : float32_u = #42.
                        ^^^^
Error: This constant has type "float#" but an expression was expected of type
         "float32_u"
|}]

(* regression involving disambiguation and [protect_expansion] *)
type _ t = T : int t

let f (type a) (x : a t) : a = match x with T -> 5
[%%expect{|
type _ t = T : int t
val f : 'a t -> 'a = <fun>
|}]

(* regression involving disambiguation and [expand_head] *)
type 'a t = 'a

let f : 'a. 'a -> 'a t -> unit = fun _ _ -> ()
let () = f 0l 1
[%%expect{|
type 'a t = 'a
val f : 'a -> 'a t -> unit = <fun>
|}, Principal{|
type 'a t = 'a
val f : 'a -> 'a t -> unit = <fun>
Line 4, characters 14-15:
4 | let () = f 0l 1
                  ^
Warning 18 [not-principal]: this type-based integer literal disambiguation is
  not principal.
|}]

(*****************************************)
(* Patterns *)

let f x =
  match x with
  | #4L -> `Four
  | #5L -> `Five
  | _ -> `Other
;;

f #4L;;
[%%expect {|
val f : int64_u -> [> `Five | `Four | `Other ] = <fun>
- : [> `Five | `Four | `Other ] = `Four
|}];;

let f_tydi (x : nativeint) =
  match x with
  | 4 -> `Four
  | 5 -> `Five
  | _ -> `Other
;;

f_tydi 5;;
f_tydi 6;;
[%%expect {|
val f_tydi : nativeint -> [> `Five | `Four | `Other ] = <fun>
- : [> `Five | `Four | `Other ] = `Five
- : [> `Five | `Four | `Other ] = `Other
|}];;

let f_tydi (x : nativeint_u) =
  match x with
  | 4 -> `Four
  | 5 -> `Five
  | _ -> `Other
;;

f_tydi 5;;
f_tydi 6;;
[%%expect {|
val f_tydi : nativeint_u -> [> `Five | `Four | `Other ] = <fun>
- : [> `Five | `Four | `Other ] = `Five
- : [> `Five | `Four | `Other ] = `Other
|}];;


let f x =
  match x with
  | #4L -> #0L
  | #5L -> #1L
  | x ->  x
;;

test_int64 "result" (f #7L);;
[%%expect {|
val f : int64_u -> int64_u = <fun>
result: 7
- : unit = ()
|}];;

let f x =
  match x with
  | #0L -> #0L
  | #1L -> #0L
  | #2L -> #0L
  | #4L -> #0L
  | #5L -> #1L
;;

test_int64 "result" (f #7L);;
(* This is here to test the [partial-match] warning *)
[%%expect {|
Lines 2-7, characters 2-14:
2 | ..match x with
3 |   | #0L -> #0L
4 |   | #1L -> #0L
5 |   | #2L -> #0L
6 |   | #4L -> #0L
7 |   | #5L -> #1L
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "#3L"

val f : int64_u -> int64_u = <fun>
Exception: Match_failure ("", 2, 2).
|}];;

let f x =
  match x with
  | #4. -> `Four
  | #5. -> `Five
  | _ -> `Other
;;

f #5.;;
[%%expect {|
val f : float# -> [> `Five | `Four | `Other ] = <fun>
- : [> `Five | `Four | `Other ] = `Five
|}];;

let is_42 (x : float#) =
  match x with
  | 42. -> true
  | _ -> false

let fourty_two_is_42 = is_42 #42.
let fourty_three_is_42 = is_42 #43.
[%%expect{|
val is_42 : float# -> bool = <fun>
val fourty_two_is_42 : bool = true
val fourty_three_is_42 : bool = false
|}]

let f x =
  match x with
  | #4. -> #0.
  | #5. -> #1.
  | x ->  x
;;

test_float "result" (f #7.);;
[%%expect {|
val f : float# -> float# = <fun>
result: 7.000000
- : unit = ()
|}];;

let f x =
  match x with
  | #4. -> #0.
  | #5. -> #1.
;;

test_float "result" (f #7.);;
(* This is here to test the [partial-match] warning *)
[%%expect {|
Lines 2-4, characters 2-14:
2 | ..match x with
3 |   | #4. -> #0.
4 |   | #5. -> #1.
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "#0."

val f : float# -> float# = <fun>
Exception: Match_failure ("", 2, 2).
|}];;

let f x =
  match x with
  | #0m -> -#4m
  | #1m -> -#3m
  | #2m -> -#2m
  | #3m -> -#1m
  | #4m -> #0m
  | #5m -> #1m
;;
test_int "result" (f #10m);;
(* This is here to test the [partial-match] warning *)
[%%expect {|
Lines 2-8, characters 2-14:
2 | ..match x with
3 |   | #0m -> -#4m
4 |   | #1m -> -#3m
5 |   | #2m -> -#2m
6 |   | #3m -> -#1m
7 |   | #4m -> #0m
8 |   | #5m -> #1m
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "#6m"

val f : int# -> int# = <fun>
Exception: Match_failure ("", 2, 2).
|}];;

(* unsigned literals *)

let invalid_literal x =
  match[@ocaml.warning "-not-principal"] x with
  | (0 : uint16_u) | 1 | 2 -> ()
  | -1 -> ()
[%%expect {|
Line 4, characters 4-6:
4 |   | -1 -> ()
        ^^
Error: Found signed literal, but expected a literal of type "uint16_u".
|}];;

let f (x : uint8_u) =
  match x with
  | 0 -> 0
  | 127 -> 1
  | 128 -> 2
  | 255 -> 3
  | _ -> -1
;;

[f 0; f 127; f 128; f 255; f 254];;
[%%expect {|
val f : uint8_u -> int = <fun>
- : int list = [0; 1; 2; 3; -1]
|}];;

let exhaustive_match (x : uint8_u) =
  match x with
  | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16
  | 17 | 18 | 19 | 20 | 21 | 22 | 23 | 24 | 25 | 26 | 27 | 28 | 29 | 30 | 31
  | 32 | 33 | 34 | 35 | 36 | 37 | 38 | 39 | 40 | 41 | 42 | 43 | 44 | 45 | 46
  | 47 | 48 | 49 | 50 | 51 | 52 | 53 | 54 | 55 | 56 | 57 | 58 | 59 | 60 | 61
  | 62 | 63 | 64 | 65 | 66 | 67 | 68 | 69 | 70 | 71 | 72 | 73 | 74 | 75 | 76
  | 77 | 78 | 79 | 80 | 81 | 82 | 83 | 84 | 85 | 86 | 87 | 88 | 89 | 90 | 91
  | 92 | 93 | 94 | 95 | 96 | 97 | 98 | 99 | 100 | 101 | 102 | 103 | 104 | 105
  | 106 | 107 | 108 | 109 | 110 | 111 | 112 | 113 | 114 | 115 | 116 | 117 | 118
  | 119 | 120 | 121 | 122 | 123 | 124 | 125 | 126 | 127 | 128 | 129 | 130 | 131
  | 132 | 133 | 134 | 135 | 136 | 137 | 138 | 139 | 140 | 141 | 142 | 143 | 144
  | 145 | 146 | 147 | 148 | 149 | 150 | 151 | 152 | 153 | 154 | 155 | 156 | 157
  | 158 | 159 | 160 | 161 | 162 | 163 | 164 | 165 | 166 | 167 | 168 | 169 | 170
  | 171 | 172 | 173 | 174 | 175 | 176 | 177 | 178 | 179 | 180 | 181 | 182 | 183
  | 184 | 185 | 186 | 187 | 188 | 189 | 190 | 191 | 192 | 193 | 194 | 195 | 196
  | 197 | 198 | 199 | 200 | 201 | 202 | 203 | 204 | 205 | 206 | 207 | 208 | 209
  | 210 | 211 | 212 | 213 | 214 | 215 | 216 | 217 | 218 | 219 | 220 | 221 | 222
  | 223 | 224 | 225 | 226 | 227 | 228 | 229 | 230 | 231 | 232 | 233 | 234 | 235
  | 236 | 237 | 238 | 239 | 240 | 241 | 242 | 243 | 244 | 245 | 246 | 247 | 248
  | 249 | 250 | 251 | 252 | 253 | 254 | 255 -> ()
[%%expect {|
val exhaustive_match : uint8_u -> unit = <fun>
|}];;

let exhaustive_match (x : uint8_u) =
  match x with
  | '\x00'..'\xff' -> ()
[%%expect {|
val exhaustive_match : uint8_u -> unit = <fun>
|}];;

let inexhaustive_match (x : uint8_u) =
  match x with
  | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16
  | 17 | 18 | 19 | 20 | 21 | 22 | 23 | 24 | 25 | 26 | 27 | 28 | 29 | 30 | 31
  | 32 | 33 | 34 | 35 | 36 | 37 | 38 | 39 | 40 | 41 | 42 | 43 | 44 | 45 | 46
  | 47 | 48 | 49 | 50 | 51 | 52 | 53 | 54 | 55 | 56 | 57 | 58 | 59 | 60 | 61
  | 62 | 63 | 64 | 65 | 66 | 67 | 68 | 69 | 70 | 71 | 72 | 73 | 74 | 75 | 76
  | 77 | 78 | 79 | 80 | 81 | 82 | 83 | 84 | 85 | 86 | 87 | 88 | 89 | 90 | 91
  | 92 | 93 | 94 | 95 | 96 | 97 | 98 | 99 | 100 | 101 | 102 | 103 | 104 | 105
  | 106 | 107 | 108 | 109 | 110 | 111 | 112 | 113 | 114 | 115 | 116 | 117 | 118
  | 119 | 120 | 121 | 122 | 123 | 124 | 125 | 126 | 127 | 128 | 129 | 130 | 131
  | 132 | 133 | 134 | 135 | 136 | 137 | 138 | 139 | 140 | 141 | 142 | 143 | 144
  | 145 | 146 | 147 | 148 | 149 | 150 | 151 | 152 | 153 | 154 | 155 | 156 | 157
  | 158 | 159 | 160 | 161 | 162 | 163 | 164 | 165 | 166 | 167 | 168 | 169 | 170
  | 171 | 172 | 173 | 174 | 175 | 176 | 177 | 178 | 179 | 180 | 181 | 182 | 183
  | 184 | 185 | 186 | 187 | 188 | 189 | 190 | 191 | 192 | 193 | 194 | 195 | 196
  | 197 | 198 | 199 | 200 | 201 | 202 | 203 | 204 | 205 | 206 | 207 | 208 | 209
  | 210 | 211 | 212 | 213 | 214 | 215 | 216 | 217 | 218 | 219 | 220 | 221 | 222
  | 223 | 224 | 225 | 226 | 227 | 228 | 229 | 230 | 231 | 232 | 233 | 234 | 235
  | 236 | 237 | 238 | 239 | 240 | 241 | 242 | 243 | 244 | 245 | 246 | 247 | 248
  | 249 | 250 | 251 | 252 | 253 | 254 -> ()
[%%expect {|
Lines 2-21, characters 2-43:
 2 | ..match x with
 3 |   | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 | 15 | 16
 4 |   | 17 | 18 | 19 | 20 | 21 | 22 | 23 | 24 | 25 | 26 | 27 | 28 | 29 | 30 | 31
 5 |   | 32 | 33 | 34 | 35 | 36 | 37 | 38 | 39 | 40 | 41 | 42 | 43 | 44 | 45 | 46
 6 |   | 47 | 48 | 49 | 50 | 51 | 52 | 53 | 54 | 55 | 56 | 57 | 58 | 59 | 60 | 61
...
18 |   | 210 | 211 | 212 | 213 | 214 | 215 | 216 | 217 | 218 | 219 | 220 | 221 | 222
19 |   | 223 | 224 | 225 | 226 | 227 | 228 | 229 | 230 | 231 | 232 | 233 | 234 | 235
20 |   | 236 | 237 | 238 | 239 | 240 | 241 | 242 | 243 | 244 | 245 | 246 | 247 | 248
21 |   | 249 | 250 | 251 | 252 | 253 | 254 -> ()
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "255"

val inexhaustive_match : uint8_u -> unit = <fun>
|}];;

let inexhaustive_match (x : uint8_u) =
  match x with
  | '\x00'..'\xfe' -> ()
[%%expect {|
Lines 2-3, characters 2-24:
2 | ..match x with
3 |   | '\x00'..'\xfe' -> ()
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "255"

val inexhaustive_match : uint8_u -> unit = <fun>
|}];;

let non_principal_range x =
  let _ : uint8_u = x in
  match x with
  | 'a'..'d' -> ()
  | _ -> ()
[%%expect {|
val non_principal_range : uint8_u -> unit = <fun>
|}, Principal{|
Line 4, characters 4-12:
4 |   | 'a'..'d' -> ()
        ^^^^^^^^
Warning 18 [not-principal]: this type-based char literal disambiguation is
  not principal.

Line 4, characters 4-12:
4 |   | 'a'..'d' -> ()
        ^^^^^^^^
Warning 18 [not-principal]: this type-based char literal disambiguation is
  not principal.

Line 4, characters 4-12:
4 |   | 'a'..'d' -> ()
        ^^^^^^^^
Warning 18 [not-principal]: this type-based char literal disambiguation is
  not principal.

Line 4, characters 4-12:
4 |   | 'a'..'d' -> ()
        ^^^^^^^^
Warning 18 [not-principal]: this type-based char literal disambiguation is
  not principal.

val non_principal_range : uint8_u -> unit = <fun>
|}];;

(*****************************************)
(* Lexing edge cases *)

(* Unboxed literals at the beginning of the line aren't directives. *)
let f1 (_ : float#) (_ : int64_u) = ();;
let f2 (_ : float#) (_ : float#) = ();;
let () = f1
#2.
#2L
;;

let () = f2
#2. #2.
;;

[%%expect{|
val f1 : float# -> int64_u -> unit = <fun>
val f2 : float# -> float# -> unit = <fun>
|}];;

let f _ _ = ();;
let () = f
(* This lexes as a directive. #2 is not a valid unboxed int literal
   anyway, as it lacks a suffix.
*)
#2 "literals.ml"
()
()
;;

[%%expect{|
val f : 'a -> 'b -> unit = <fun>
|}];;
