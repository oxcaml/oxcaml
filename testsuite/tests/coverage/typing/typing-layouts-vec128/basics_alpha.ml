(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-vec128/basics_alpha.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* This file contains typing tests for the layout [vec128].

   Runtime tests for the 128-bit unboxed vector types can be found in
   [unboxed_vec128.ml] and [tests/simd/*_u.ml]. The type [int64x2#] here is
   used as a convenient example of a concrete [vec128] type in some tests,
   but its behavior isn't the primary purpose of this test. *)
type t_vec128 : vec128
[%%expect.type {|
type t_vec128 : vec128
|}]
type ('a : vec128) t_vec128_id = 'a
[%%expect.type {|
type ('a : vec128) t_vec128_id = 'a
|}]

(*********************************)
(* Test 1: The identity function *)

let f1_1 (x : t_vec128) = x
[%%expect.type {|
val f1_1 : t_vec128 -> t_vec128
|}]
let f1_2 (x : 'a t_vec128_id) = x
[%%expect.type {|
val f1_2 : ('a : vec128). 'a t_vec128_id -> 'a t_vec128_id
|}]
let f1_3 (x : int64x2#) = x
[%%expect.type {|
val f1_3 : int64x2# -> int64x2#
|}]
;;

(**************************************************)
(* Test 10: Invalid uses of vec128 and externals *)

(* Valid uses of vec128 in externals are tested elsewhere - this is just a test
   for uses the typechecker should reject.  In particular
   - if using a non-value layout in an external, you must supply separate
     bytecode and native code implementations,
   - [@unboxed] is allowed on unboxed types but has no effect. Same is not
     true for [@untagged].
*)
external f10_1 : int -> bool -> int64x2# = "foo"
[%%expect.error {|
File "_", line 1, characters 0-48:
Error: The native code version of the primitive is mandatory
       for types with non-value layouts.
|}]
;;

class c12_3 = object method x : t_vec128 = assert false end
[%%expect.error {|
File "_", line 1, characters 21-55:
Error: The method x has type t_vec128 but is expected to have type
         ('a : value)
       The layout of t_vec128 is vec128
         because of the definition of t_vec128 at file "<phrase_0>", line 1, characters 0-22.
       But the layout of t_vec128 must be a value layout
         because it's the type of an object field.
|}]
;;

class type c12_6 = object method x : int64x2# end
[%%expect.error {|
File "_", line 1, characters 26-45:
Error: The method x has type int64x2# but is expected to have type
         ('a : value)
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's the type of an object field.
|}]
;;
