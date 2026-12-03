(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-box/record_disambiguation.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Type-directed disambiguation of records whose expected type is a box of an
   implicit unboxed record type, which is the boxed record type. *)

type r = { a : int64_u; b : string }
[%%expect.type {|
type r = { a : int64_u; b : string; }
|}]
type s = { a : int; b : string }
[%%expect.type {|
type s = { a : int; b : string; }
|}]


let x : r# box = { a = #1L; b = "x" }
[%%expect.type {|
val x : r
|}]


type u = #{ c : int; d : string }
[%%expect.type {|
type u = #{ c : int; d : string; }
|}]
let x : u box = { c = 1; d = "x" }
[%%expect.error {|
File "_", line 1, characters 16-34:
Error: This expression should not be a record, the expected type is u box
|}]


let x : u box = #{ c = 1; d = "x" }
[%%expect.error {|
File "_", line 1, characters 16-35:
Error: This expression should not be a unboxed record, the expected type is
       u box
|}]

