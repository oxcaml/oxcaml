(* TEST
 flambda2;
 include stdlib_upstream_compatible;
 {
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

(* This file contains typing tests for the layout [float64].

   Runtime tests for the type [float#] can be found in the [unboxed_float] and
   [alloc] tests in this directory.  The type [float#] here is used as a
   convenient example of a concrete [float64] type in some tests, but its
   behavior isn't the primary purpose of this test. *)

type t_float64 : float64
type ('a : float64) t_float64_id = 'a
external of_f64 : float# -> t_float64 = "%opaque"

(*********************************)
(* Test 1: The identity function *)

let f1_1 (x : t_float64) = x;;
let f1_2 (x : 'a t_float64_id) = x;;
let f1_3 (x : float#) = x;;
[%%expect.type {|
type t_float64 : float64
type ('a : float64) t_float64_id = 'a
external of_f64 : float# -> t_float64 = "%opaque"
val f1_1 : t_float64 -> t_float64
val f1_2 : ('a : float64). 'a t_float64_id -> 'a t_float64_id
val f1_3 : float# -> float#
|}];;

(*****************************************)
(* Test 2: You can let-bind them locally *)
let f2_1 (x : t_float64) =
  let y = x in
  y;;

let f2_2 (x : 'a t_float64_id) =
  let y = x in
  y;;

let f2_3 (x : float#) =
  let y = x in
  y;;
[%%expect.type {|
val f2_1 : t_float64 -> t_float64
val f2_2 : ('a : float64). 'a t_float64_id -> 'a t_float64_id
val f2_3 : float# -> float#
|}];;

(**********************************)
(* Test 3: Module-level bindings. *)

let x3_1 : t_float64 = of_f64 #42.0;;
[%%expect.type {|
val x3_1 : t_float64
|}];;

let x3_2_1 : 'a t_float64_id = #42.0;;
let x3_2_2 : 'a t_float64_id = of_f64 #42.0;;
[%%expect.type {|
val x3_2_1 : float# t_float64_id
val x3_2_2 : t_float64 t_float64_id
|}];;

let x3_3 : float# = #42.0;;
[%%expect.type {|
val x3_3 : float#
|}];;

module M3_4 = struct
  let x : t_float64 = of_f64 #42.0
end
[%%expect.type {|
module M3_4 : sig val x : t_float64 end
|}];;

module M3_5 = struct
  let f (x : float#) = x

  let y = f #42.0
end
[%%expect.type {|
module M3_5 : sig val f : float# -> float# val y : float# end
|}];;

(**********************************)
(* Test 4: Putting them in tuples *)

let f4_1 (x : t_float64) = x, false;;
[%%expect.type {|
val f4_1 : t_float64 -> t_float64 * bool
|}];;

let f4_2 (x : 'a t_float64_id) = x, false;;
[%%expect.type {|
val f4_2 : ('a : float64). 'a t_float64_id -> 'a t_float64_id * bool
|}];;

let f4_3 (x : float#) = x, false;;
[%%expect.type {|
val f4_3 : float# -> float# * bool
|}];;

type t4_4 = t_float64 * string;;
[%%expect.type {|
type t4_4 = t_float64 * string
|}];;

type t4_5 = int * float#;;
[%%expect.type {|
type t4_5 = int * float#
|}];;

type ('a : float64) t4_6 = 'a * 'a
[%%expect.type {|
type ('a : float64) t4_6 = 'a * 'a
|}];;

(* check for layout propagation *)
type ('a : float64, 'b) t4_7 = ('a as 'b) -> ('b * 'b);;
[%%expect.type {|
type ('a : float64, 'b) t4_7 = 'a -> 'a * 'a constraint 'b = 'a
|}]

(*****************************************)
(* Test 5: Can be put in some structures *)

(* all-float64 records are allowed, as are some records that mix float64 and
   value fields. See [tests/typing-layouts/mixed_records.ml] for tests of mixed
   records.
*)
type t5_1 = { x : t_float64 };;
[%%expect.type {|
type t5_1 = { x : t_float64; }
|}];;

type t5_3 = { x : t_float64 } [@@unboxed];;
[%%expect.type {|
type t5_3 = { x : t_float64; } [@@unboxed]
|}];;

(* all-float64 constructor args are also allowed, as are some constructors that
   mix float64 and value fields. See
   [tests/typing-layouts/mixed_constructor_args.ml] for tests of mixed
   constructor args. *)
type t5_4 = A of t_float64;;
[%%expect.type {|
type t5_4 = A of t_float64
|}];;

type t5_5 = A of int * t_float64;;
[%%expect.type {|
type t5_5 = A of int * t_float64
|}];;

type t5_6 = A of t_float64 [@@unboxed];;
[%%expect.type {|
type t5_6 = A of t_float64 [@@unboxed]
|}];;

type t5_6_1 = A of { x : t_float64 } [@@unboxed];;
[%%expect.type {|
type t5_6_1 = A of { x : t_float64; } [@@unboxed]
|}];;

type ('a : float64) t5_7 = A of int
type ('a : float64) t5_8 = A of 'a;;
[%%expect.type {|
type ('a : float64) t5_7 = A of int
type ('a : float64) t5_8 = A of 'a
|}]

type ('a : float64, 'b : float64) t5_9 = {x : 'a; y : 'b; z : 'a}

type 'a t5_10 = 'a t_float64_id
and 'a t5_11 = {x : 'a t5_10; y : 'a}
[%%expect.error {|
Line 4, characters 20-28:
4 | and 'a t5_11 = {x : 'a t5_10; y : 'a}
                        ^^^^^^^^
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a is float64
           because of the definition of t_float64_id at line 2, characters 0-37.
         But the layout of 'a must be a value layout
           because it instantiates an unannotated type parameter of t5_11,
           chosen to have layout value.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
[%%expect.type {|
type ('a : float64, 'b : float64) t5_9 = { x : 'a; y : 'b; z : 'a; }
|}];;

type ('a : float64) t5_12 = {x : 'a; y : float#};;
[%%expect.type {|
type ('a : float64) t5_12 = { x : 'a; y : float#; }
|}];;

type ('a : float64) t5_13 = {x : 'a; y : float#};;
[%%expect.type {|
type ('a : float64) t5_13 = { x : 'a; y : float#; }
|}];;

type 'a t5_14 = {x : 'a; y : float#};;
[%%expect.type {|
type 'a t5_14 = { x : 'a; y : float#; }
|}];;

type ufref = { mutable contents : float# };;
[%%expect.type {|
type ufref = { mutable contents : float#; }
|}];;

(**************************************************)
(* Test 6: Can be put at top level of signatures. *)
module type S6_1 = sig val x : t_float64 end

let f6 (m : (module S6_1)) = let module M6 = (val m) in M6.x;;
[%%expect.type {|
module type S6_1 = sig val x : t_float64 end
val f6 : (module S6_1) -> t_float64
|}];;

module type S6_2 = sig val x : 'a t_float64_id end
[%%expect.type {|
module type S6_2 = sig val x : ('a : float64). 'a t_float64_id end
|}];;

module type S6_3 = sig val x : float# end
[%%expect.type {|
module type S6_3 = sig val x : float# end
|}];;


(*********************************************************)
(* Test 7: Can't be used as polymorphic variant argument *)
let f7_1 (x : t_float64) = `A x;;
[%%expect.error {|
Line 1, characters 30-31:
1 | let f7_1 (x : t_float64) = `A x;;
                                  ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value_or_null)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]
[%%expect.type {|
|}];;

let f7_2 (x : 'a t_float64_id) = `A x;;
[%%expect.error {|
Line 1, characters 36-37:
1 | let f7_2 (x : 'a t_float64_id) = `A x;;
                                        ^
Error: The value "x" has type "'a t_float64_id" = "('a : float64)"
       but an expression was expected of type "('b : value_or_null)"
       The layout of 'a t_float64_id is float64
         because of the definition of t_float64_id at line 2, characters 0-37.
       But the layout of 'a t_float64_id must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]
[%%expect.type {|
|}];;

let f7_3 (x : float#) = `A x;;
[%%expect.error {|
Line 1, characters 27-28:
1 | let f7_3 (x : float#) = `A x;;
                               ^
Error: The value "x" has type "float#" but an expression was expected of type
         "('a : value_or_null)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]
[%%expect.type {|
|}];;

type f7_4 = [ `A of t_float64 ];;
[%%expect.error {|
Line 1, characters 20-29:
1 | type f7_4 = [ `A of t_float64 ];;
                        ^^^^^^^^^
Error: Polymorphic variant constructor argument types must have layout value.
       The layout of "t_float64" is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of "t_float64" must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]
[%%expect.type {|
|}];;

type ('a : float64) f7_5 = [ `A of 'a ];;
[%%expect.error {|
Line 1, characters 35-37:
1 | type ('a : float64) f7_5 = [ `A of 'a ];;
                                       ^^
Error: Polymorphic variant constructor argument types must have layout value.
       The layout of "'a" is float64
         because of the annotation on 'a in the declaration of the type f7_5.
       But the layout of "'a" must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]
[%%expect.type {|
|}];;

(************************************************************)
(* Test 8: Normal polymorphic functions don't work on them. *)

let make_t_float64 () : t_float64 = assert false
let make_t_float64_id () : 'a t_float64_id = assert false
let make_floatu () : float# = assert false

let id_value x = x;;
[%%expect.type {|
val make_t_float64 : unit -> t_float64
val make_t_float64_id : ('a : float64). unit -> 'a t_float64_id
val make_floatu : unit -> float#
val id_value : ('a : float64). 'a -> 'a
|}];;

let x8_1 = id_value (make_t_float64 ());;
[%%expect.type {|
val x8_1 : t_float64
|}];;

let x8_2 = id_value (make_t_float64_id ());;
[%%expect.type {|
val x8_2 : ('a : float64). 'a t_float64_id
|}];;

let x8_3 = id_value (make_floatu ());;
[%%expect.type {|
val x8_3 : float#
|}];;

(*************************************)
(* Test 9: But float64 functions do. *)

let twice f (x : 'a t_float64_id) = f (f x)

let f9_1 () = twice f1_1 (make_t_float64 ())
let f9_2 () = twice f1_2 (make_t_float64_id ())
let f9_3 () = twice f1_3 (make_floatu ());;
[%%expect.type {|
val twice :
  ('a : float64).
    ('a t_float64_id -> 'a t_float64_id) ->
    'a t_float64_id -> 'a t_float64_id
val f9_1 : unit -> t_float64 t_float64_id
val f9_2 : ('a : float64). unit -> 'a t_float64_id
val f9_3 : unit -> float# t_float64_id
|}];;

(**************************************************)
(* Test 10: Invalid uses of float64 and externals *)

(* Valid uses of float64 in externals are tested elsewhere - this is just a test
   for uses the typechecker should reject.  In particular
   - if using a non-value layout in an external, you must supply separate
     bytecode and native code implementations,
   - if using a non-value layout in an external, you may not use the old-style
     unboxed float directive, and
   - [@unboxed] is allowed on unboxed types but has no effect. Same is not
     true for [@untagged].
*)

external f10_1 : int -> bool -> float# = "foo";;
[%%expect.error {|
Line 1, characters 0-46:
1 | external f10_1 : int -> bool -> float# = "foo";;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The native code version of the primitive is mandatory
       for types with non-value layouts.
|}]
[%%expect.type {|
|}];;

external f10_2 : t_float64 -> int = "foo";;
[%%expect.error {|
Line 1, characters 0-41:
1 | external f10_2 : t_float64 -> int = "foo";;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The native code version of the primitive is mandatory
       for types with non-value layouts.
|}]
[%%expect.type {|
|}];;

external f10_3 : float -> t_float64  = "foo" "bar" "float";;
[%%expect.error {|
Line 1, characters 0-58:
1 | external f10_3 : float -> t_float64  = "foo" "bar" "float";;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Cannot use "float" in conjunction with types of non-value layouts.
|}]
[%%expect.type {|
|}];;

external f10_4 : int -> float# -> float  = "foo" "bar" "float";;
[%%expect.error {|
Line 1, characters 0-62:
1 | external f10_4 : int -> float# -> float  = "foo" "bar" "float";;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Cannot use "float" in conjunction with types of non-value layouts.
|}]
[%%expect.type {|
|}];;

external f10_5 : float# -> bool -> string  = "foo" "bar" "float";;
[%%expect.error {|
Line 1, characters 0-64:
1 | external f10_5 : float# -> bool -> string  = "foo" "bar" "float";;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Cannot use "float" in conjunction with types of non-value layouts.
|}]
[%%expect.type {|
|}];;

external f10_6 : (float#[@unboxed]) -> bool -> string  = "foo" "bar";;
[%%expect.type {|
external f10_6 : float# -> bool -> string = "foo" "bar"
|}];;

external f10_7 : string -> (float#[@unboxed])  = "foo" "bar";;
[%%expect.type {|
external f10_7 : string -> float# = "foo" "bar"
|}];;

external f10_8 : float -> float#  = "foo" "bar" [@@unboxed];;
[%%expect.type {|
external f10_8 : (float [@unboxed]) -> float# = "foo" "bar"
|}];;

external f10_9 : (float#[@untagged]) -> bool -> string  = "foo" "bar";;
[%%expect.error {|
Line 1, characters 18-24:
1 | external f10_9 : (float#[@untagged]) -> bool -> string  = "foo" "bar";;
                      ^^^^^^
Error: Don't know how to untag this type. Only "int", and
       other immediate types can be untagged.
|}]
[%%expect.type {|
|}];;

external f10_10 : string -> (float#[@untagged])  = "foo" "bar";;
[%%expect.error {|
Line 1, characters 29-35:
1 | external f10_10 : string -> (float#[@untagged])  = "foo" "bar";;
                                 ^^^^^^
Error: Don't know how to untag this type. Only "int", and
       other immediate types can be untagged.
|}]
[%%expect.type {|
|}];;

(**************************************************)
(* Test 11: float64 banned in extensible variants *)

(* CR layouts v5.9: Allow mixed extensible variant blocks. *)

type t11_1 = ..

type t11_1 += A of t_float64;;
[%%expect.error {|
Line 3, characters 14-28:
3 | type t11_1 += A of t_float64;;
                  ^^^^^^^^^^^^^^
Error: Extensible types can't have fields of unboxed type.
       Consider wrapping the unboxed fields in a record.
|}]
[%%expect.type {|
type t11_1 = ..
|}]

type t11_1 += B of float#;;
[%%expect.error {|
Line 1, characters 14-25:
1 | type t11_1 += B of float#;;
                  ^^^^^^^^^^^
Error: Extensible types can't have fields of unboxed type.
       Consider wrapping the unboxed fields in a record.
|}]
[%%expect.type {|
|}]

type ('a : float64) t11_2 = ..

type 'a t11_2 += A of int

type 'a t11_2 += B of 'a;;

[%%expect.error {|
Line 5, characters 17-24:
5 | type 'a t11_2 += B of 'a;;
                     ^^^^^^^
Error: Extensible types can't have fields of unboxed type.
       Consider wrapping the unboxed fields in a record.
|}]
[%%expect.type {|
type ('a : float64) t11_2 = ..
type 'a t11_2 += A of int
|}]

(* Some extensible variants aren't supported, though. *)

type t11_1 += C of t_float64 * string;;

[%%expect.error {|
Line 1, characters 14-37:
1 | type t11_1 += C of t_float64 * string;;
                  ^^^^^^^^^^^^^^^^^^^^^^^
Error: Extensible types can't have fields of unboxed type.
       Consider wrapping the unboxed fields in a record.
|}]
[%%expect.type {|
|}]

(***************************************)
(* Test 12: float64 in objects/classes *)

(* First, disallowed uses: in object types, class parameters, etc. *)
type t12_1 = < x : t_float64 >;;
[%%expect.error {|
Line 1, characters 15-28:
1 | type t12_1 = < x : t_float64 >;;
                   ^^^^^^^^^^^^^
Error: Object field types must have layout value.
       The layout of "t_float64" is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of "t_float64" must be a value layout
         because it's the type of an object field.
|}]
[%%expect.type {|
|}];;

type ('a : float64) t12_2 = < x : 'a >;;
[%%expect.error {|
Line 1, characters 30-36:
1 | type ('a : float64) t12_2 = < x : 'a >;;
                                  ^^^^^^
Error: Object field types must have layout value.
       The layout of "'a" is float64
         because of the annotation on 'a in the declaration of the type t12_2.
       But the layout of "'a" must be a value layout
         because it's the type of an object field.
|}]
[%%expect.type {|
|}]

class c12_3 = object method x : t_float64 = assert false end;;
[%%expect.error {|
Line 1, characters 21-56:
1 | class c12_3 = object method x : t_float64 = assert false end;;
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The method "x" has type "t_float64" but is expected to have type
         "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of an object field.
|}]
[%%expect.type {|
|}];;

class ['a] c12_4 = object
  method x : 'a t_float64_id -> 'a t_float64_id = assert false
end;;
[%%expect.error {|
Line 2, characters 13-15:
2 |   method x : 'a t_float64_id -> 'a t_float64_id = assert false
                 ^^
Error: This type "('a : value)" should be an instance of type "('b : float64)"
       The layout of 'a is value
         because it's a type argument to a class constructor.
       But the layout of 'a must overlap with float64
         because of the definition of t_float64_id at line 2, characters 0-37.
|}]
[%%expect.type {|
|}];;

class c12_5 = object val x : t_float64 = assert false end;;
[%%expect.error {|
Line 1, characters 25-26:
1 | class c12_5 = object val x : t_float64 = assert false end;;
                             ^
Error: Variables bound in a class must have layout value.
       The layout of x is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of x must be a value layout
         because it's the type of a class field.
|}]
[%%expect.type {|
|}];;

class type c12_6 = object method x : float# end;;
[%%expect.error {|
Line 1, characters 26-43:
1 | class type c12_6 = object method x : float# end;;
                              ^^^^^^^^^^^^^^^^^
Error: The method "x" has type "float#" but is expected to have type "('a : value)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because it's the type of an object field.
|}]
[%%expect.type {|
|}];;

class type c12_7 = object val x : float# end
[%%expect.error {|
Line 1, characters 26-40:
1 | class type c12_7 = object val x : float# end
                              ^^^^^^^^^^^^^^
Error: Variables bound in a class must have layout value.
       The layout of x is float64
         because it is the unboxed version of the primitive type float.
       But the layout of x must be a value layout
         because it's the type of an instance variable.
|}]
[%%expect.type {|
|}];;

class type ['a] c12_8 = object
  val x : 'a t_float64_id -> 'a t_float64_id
end
[%%expect.error {|
Line 2, characters 10-12:
2 |   val x : 'a t_float64_id -> 'a t_float64_id
              ^^
Error: This type "('a : value)" should be an instance of type "('b : float64)"
       The layout of 'a is value
         because it's a type argument to a class constructor.
       But the layout of 'a must overlap with float64
         because of the definition of t_float64_id at line 2, characters 0-37.
|}]
[%%expect.type {|
|}];;

(* Second, allowed uses: as method parameters / returns *)
type t12_8 = < f : t_float64 -> t_float64 >
let f12_9 (o : t12_8) x = o#f x
let f12_10 o (y : t_float64) : t_float64 = o#baz y y y;;
class ['a] c12_11 = object
  method x : t_float64 -> 'a = assert false
end;;
class ['a] c12_12 = object
  method x : 'a -> t_float64 = assert false
end;;
[%%expect.type {|
type t12_8 = < f : t_float64 -> t_float64 >
val f12_9 : t12_8 -> t_float64 -> t_float64
val f12_10 :
  < baz : t_float64 -> t_float64 -> t_float64 -> t_float64; .. > ->
  t_float64 -> t_float64
class ['a] c12_11 : object method x : t_float64 -> 'a end
class ['a] c12_12 : object method x : 'a -> t_float64 end
|}];;

(* Third, another disallowed use: capture in an object. *)
let f12_13 m1 m2 = object
  val f = fun () ->
    let _ = f1_1 m1 in
    let _ = f1_1 m2 in
    ()
end;;
[%%expect.error {|
Line 3, characters 17-19:
3 |     let _ = f1_1 m1 in
                     ^^
Error: The value "m1" has type "('a : value_or_null)"
       but an expression was expected of type "t_float64"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a variable captured in an object.
|}]
[%%expect.type {|
|}];;

let f12_14 (m1 : t_float64) (m2 : t_float64) = object
  val f = fun () ->
    let _ = f1_1 m1 in
    let _ = f1_1 m2 in
    ()
end;;
[%%expect.error {|
Line 3, characters 17-19:
3 |     let _ = f1_1 m1 in
                     ^^
Error: "m1" must have a type of layout value because it is captured by an object.
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a variable captured in an object.
|}]
[%%expect.type {|
|}];;

(*********************************************************************)
(* Test 13: Ad-hoc polymorphic operations don't work on float64 yet. *)

(* CR layouts v5: Remember to handle the case of calling these on structures
   containing other layouts. *)

let f13_1 (x : t_float64) = x = x;;
[%%expect.error {|
Line 1, characters 28-29:
1 | let f13_1 (x : t_float64) = x = x;;
                                ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value_or_null)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout.
|}]
[%%expect.type {|
|}];;

let f13_2 (x : t_float64) = compare x x;;
[%%expect.error {|
Line 1, characters 36-37:
1 | let f13_2 (x : t_float64) = compare x x;;
                                        ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value_or_null)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout.
|}]
[%%expect.type {|
|}];;

let f13_3 (x : t_float64) = Marshal.to_bytes x;;
[%%expect.error {|
Line 1, characters 45-46:
1 | let f13_3 (x : t_float64) = Marshal.to_bytes x;;
                                                 ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value_or_null)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout.
|}]
[%%expect.type {|
|}];;

let f13_4 (x : t_float64) = Hashtbl.hash x;;
[%%expect.error {|
Line 1, characters 41-42:
1 | let f13_4 (x : t_float64) = Hashtbl.hash x;;
                                             ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 1, characters 0-24.
       But the layout of t_float64 must be a value layout.
|}]
[%%expect.type {|
|}];;

(***********************************************************)
(* Test 14: unboxed float records work like normal records *)

module FU = Stdlib_upstream_compatible.Float_u

type t14_1 = { x : float#; y : float# }

(* pattern matching *)
let f14_1 {x;y} = FU.sub x y

(* construction *)
let r14 = { x = #3.14; y = #2.72 }

let sum14_1 = FU.to_float (f14_1 r14)

(* projection *)
let f14_2 ({y;_} as r) = FU.sub r.x y

let sum14_2 = FU.to_float (f14_1 r14)

type t14_2 = { mutable a : float#; b : float#; mutable c : float# }

let f14_3 ({b; c; _} as r) =
  (* pure record update *)
  let r' = { r with b = #20.0; c = r.a } in
  (* mutation *)
  r.a <- FU.sub r.a r'.b;
  r'.a <- #42.0;
  r'

let a, b, c, a', b', c' =
  let r = {a = #3.1; b = -#0.42; c = #27.7 } in
  let r' = f14_3 r in
  FU.to_float r.a,
  FU.to_float r.b,
  FU.to_float r.c,
  FU.to_float r'.a,
  FU.to_float r'.b,
  FU.to_float r'.c

let f14_4 r =
  let {x; y} = r in
  FU.add x y


[%%expect.error {|
Line 1, characters 12-38:
1 | module FU = Stdlib_upstream_compatible.Float_u
                ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Unbound module "Stdlib_upstream_compatible"

Line 6, characters 18-20:
6 | let f14_1 {x;y} = FU.sub x y
                      ^^
Error: Unbound module "FU"

Line 11, characters 14-16:
11 | let sum14_1 = FU.to_float (f14_1 r14)
                   ^^
Error: Unbound module "FU"

Line 14, characters 25-27:
14 | let f14_2 ({y;_} as r) = FU.sub r.x y
                              ^^
Error: Unbound module "FU"

Line 16, characters 14-16:
16 | let sum14_2 = FU.to_float (f14_1 r14)
                   ^^
Error: Unbound module "FU"

Line 24, characters 9-11:
24 |   r.a <- FU.sub r.a r'.b;
              ^^
Error: Unbound module "FU"

Line 30, characters 11-16:
30 |   let r' = f14_3 r in
                ^^^^^
Error: Unbound value "f14_3"
Hint:   Did you mean "f1_3" or "f4_3"?

Line 40, characters 2-4:
40 |   FU.add x y
       ^^
Error: Unbound module "FU"
|}]
[%%expect.warn {|
Line 14, characters 20-21:
14 | let f14_2 ({y;_} as r) = FU.sub r.x y
                         ^
Warning 26 [unused-var]: unused variable "r".

Line 22, characters 6-8:
22 |   let r' = { r with b = #20.0; c = r.a } in
           ^^
Warning 26 [unused-var]: unused variable "r'".

Line 29, characters 6-7:
29 |   let r = {a = #3.1; b = -#0.42; c = #27.7 } in
           ^
Warning 26 [unused-var]: unused variable "r".

Line 30, characters 6-8:
30 |   let r' = f14_3 r in
           ^^
Warning 26 [unused-var]: unused variable "r'".

Line 39, characters 7-8:
39 |   let {x; y} = r in
            ^
Warning 26 [unused-var]: unused variable "x".

Line 39, characters 10-11:
39 |   let {x; y} = r in
               ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
type t14_1 = { x : float#; y : float#; }
val r14 : t14_1
type t14_2 = { mutable a : float#; b : float#; mutable c : float#; }
|}]
