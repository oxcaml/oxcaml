(* TEST
 {
   flags = "-extension layouts_beta -extension simd_beta";
   oxpect;
 }
 {
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

(* These tests show how potential ambiguities are resolved
   between the types #c and int64x2#.
*)

(* Basic syntax: int64x2# is an unboxed int64x2. *)
type t = int64x2#;;
let f (_ : int64x2#) = ();;
[%%expect.type {|
type t = int64x2#
val f : int64x2# -> unit
|}];;

type t = C of int64x2#;;
[%%expect.type {|
type t = C of int64x2#
|}];;

type t = C : int64x2# -> t;;
[%%expect.type {|
type t = C : int64x2# -> t
|}];;

(* int64x2# works as an argument to normal type constructors, not just
   classes, even though many of the rest of the tests in this file are concerned
   with classes.
*)
type t = int64x2# list;;
[%%expect.type {|
type t = int64x2# list
|}];;

let f (_ : int64x2# list) = ();;
[%%expect.type {|
val f : int64x2# list -> unit
|}];;

type t = C of int64x2# list;;
[%%expect.type {|
type t = C of int64x2# list
|}];;

type t = C : int64x2# list -> t;;
[%%expect.type {|
type t = C : int64x2# list -> t
|}];;

(* Syntax: int64x2#c
   Interpreted as type application of [c] to [int64x2#].
*)
class ['a] c = object(self)
  method x :'a = assert false
end;;
[%%expect.type {|
class ['a] c : object method x : 'a end
|}];;

type t = int64x2#c;;
[%%expect.error {|
Line 1, characters 9-17:
1 | type t = int64x2#c;;
             ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

let f (_ : int64x2#c) = ();;
[%%expect.error {|
Line 1, characters 11-19:
1 | let f (_ : int64x2#c) = ();;
               ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C of int64x2#c;;
[%%expect.error {|
Line 1, characters 14-22:
1 | type t = C of int64x2#c;;
                  ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C : int64x2#c -> t;;
[%%expect.error {|
Line 1, characters 13-21:
1 | type t = C : int64x2#c -> t;;
                 ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

(* Syntax: int64x2# c
   Interpreted as type application of [c] to [int64x2#].
*)
type t = int64x2# c;;
[%%expect.error {|
Line 1, characters 9-17:
1 | type t = int64x2# c;;
             ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

let f (_ : int64x2# c) = ();;
[%%expect.error {|
Line 1, characters 11-19:
1 | let f (_ : int64x2# c) = ();;
               ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C of int64x2# c;;
[%%expect.error {|
Line 1, characters 14-22:
1 | type t = C of int64x2# c;;
                  ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C : int64x2# c -> t;;
[%%expect.error {|
Line 1, characters 13-21:
1 | type t = C : int64x2# c -> t;;
                 ^^^^^^^^
Error: This type "int64x2#" should be an instance of type "('a : value)"
       The layout of int64x2# is vec128
         because it is the unboxed version of the primitive type int64x2.
       But the layout of int64x2# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

(* Syntax: int64 #c
   Interpreted as type application of [#c] to [int64].

   Note that [int64 #c] implicitly binds a type variable,
   so we need to name it with [as] to get some examples to
   typecheck.
*)
type t = int64 #c;;
[%%expect.error {|
Line 1, characters 0-17:
1 | type t = int64 #c;;
    ^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In type "int64 #c as 'a" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type t = C of int64 #c;;
[%%expect.error {|
Line 1, characters 0-22:
1 | type t = C of int64 #c;;
    ^^^^^^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In case "C of (int64 #c as 'a)" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type 'a t = (int64 #c as 'a);;
let f (_ : int64 #c) = ();;
type 'a t = C of (int64 #c as 'a);;
type t = C : int64 #c -> t;;
[%%expect.type {|
type 'a t = 'a constraint 'a = int64 #c
val f : int64 #c -> unit
type 'a t = C of 'a constraint 'a = int64 #c
type t = C : int64 #c -> t
|}];;

(* Syntax: int64 # c
   Interpreted as type application of [#c] to [int64].

   Note that [int64 #c] implicitly binds a type variable,
   so we need to name it with [as] to get some examples to
   typecheck.
*)

type t = int64 # c;;
[%%expect.error {|
Line 1, characters 0-18:
1 | type t = int64 # c;;
    ^^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In type "int64 #c as 'a" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type t = C of int64 # c;;
[%%expect.error {|
Line 1, characters 0-23:
1 | type t = C of int64 # c;;
    ^^^^^^^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In case "C of (int64 #c as 'a)" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;

type 'a t = (int64 # c as 'a);;
let f (_ : int64 # c) = ();;
type 'a t = C of (int64 # c as 'a);;
type t = C : int64 # c -> t;;
[%%expect.type {|
type 'a t = 'a constraint 'a = int64 #c
val f : int64 #c -> unit
type 'a t = C of 'a constraint 'a = int64 #c
type t = C : int64 #c -> t
|}];;

(***************************)
(* Type application: it's a type error, not a parse error. *)

type t = int int64x2#;;
[%%expect.error {|
Line 1, characters 9-21:
1 | type t = int int64x2#;;
             ^^^^^^^^^^^^
Error: The type constructor "int64x2#" expects 0 argument(s),
       but is here applied to 1 argument(s)
|}]
[%%expect.type {|
|}];;

type t = (int, int) int64x2#;;
[%%expect.error {|
Line 1, characters 9-28:
1 | type t = (int, int) int64x2#;;
             ^^^^^^^^^^^^^^^^^^^
Error: The type constructor "int64x2#" expects 0 argument(s),
       but is here applied to 2 argument(s)
|}]
[%%expect.type {|
|}];;
