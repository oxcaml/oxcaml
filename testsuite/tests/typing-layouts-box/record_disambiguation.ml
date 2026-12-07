(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Type-directed disambiguation of records whose expected type is a box of an
   implicit unboxed record type, which is the boxed record type. *)

type r = { a : int64_u; b : string }
type s = { a : int; b : string }
[%%expect.type {|
type r = { a : int64_u; b : string; }
type s = { a : int; b : string; }
|}]

let x : r# box = { a = #1L; b = "x" }
[%%expect.type {|
val x : r
|}]

let x : r# box = { a = #1L; b = "x" }
let r : r = x
[%%expect.type {|
val x : r
val r : r
|}]

let f (x : r# box) =
  match x with
  | { a = _; b } -> b
[%%expect.type {|
val f : r -> string
|}]

let f (x : r# box) = x.b
[%%expect.type {|
val f : r -> string
|}]

let f (x : r# box) = { x with b = "y" }
[%%expect.type {|
val f : r -> r
|}]

type r_box = r# box
let x : r_box = { a = #1L; b = "x" }
[%%expect.type {|
type r_box = r
val x : r_box
|}]

(* Errors *)

let x : r# box = #{ a = #1L; b = "x" }
[%%expect.error {|
Line 1, characters 17-38:
1 | let x : r# box = #{ a = #1L; b = "x" }
                     ^^^^^^^^^^^^^^^^^^^^^
Error: This unboxed record expression should be boxed instead,
       the expected type is "r"
|}]
[%%expect.type {|
|}]

type u = #{ c : int; d : string }
let x : u box = { c = 1; d = "x" }
[%%expect.error {|
Line 2, characters 16-34:
2 | let x : u box = { c = 1; d = "x" }
                    ^^^^^^^^^^^^^^^^^^
Error: This expression should not be a record, the expected type is "u box"
|}]
[%%expect.type {|
type u = #{ c : int; d : string; }
|}]

let x : u box = #{ c = 1; d = "x" }
[%%expect.error {|
Line 1, characters 16-35:
1 | let x : u box = #{ c = 1; d = "x" }
                    ^^^^^^^^^^^^^^^^^^^
Error: This expression should not be a unboxed record, the expected type is
       "u box"
|}]
[%%expect.type {|
|}]
