(* TEST
 flags = "-extension layouts_beta";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* These tests show how potential ambiguities are resolved
   between the types #c and int8#.
*)

(* Basic syntax: int8# is an unboxed int8. *)
type t = int8#;;
let f (_ : int8#) = ();;
[%%expect.type {|
type t = int8#
val f : int8# -> unit
|}];;

type t = C of int8#;;
[%%expect.type {|
type t = C of int8#
|}];;

type t = C : int8# -> t;;
[%%expect.type {|
type t = C : int8# -> t
|}];;

(* int8# works as an argument to normal type constructors, not just
   classes, even though many of the rest of the tests in this file are concerned
   with classes.
*)
type t = int8# list;;
[%%expect.type {|
type t = int8# list
|}];;

let f (_ : int8# list) = ();;
[%%expect.type {|
val f : int8# list -> unit
|}];;

type t = C of int8# list;;
[%%expect.type {|
type t = C of int8# list
|}];;

type t = C : int8# list -> t;;
[%%expect.type {|
type t = C : int8# list -> t
|}];;

(* Syntax: int8#c
   Interpreted as type application of [c] to [int8#].
*)
class ['a] c = object(self)
  method x :'a = assert false
end;;
[%%expect.type {|
class ['a] c : object method x : 'a end
|}];;

type t = int8#c;;
[%%expect.error {|
Line 1, characters 9-14:
1 | type t = int8#c;;
             ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

let f (_ : int8#c) = ();;
[%%expect.error {|
Line 1, characters 11-16:
1 | let f (_ : int8#c) = ();;
               ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C of int8#c;;
[%%expect.error {|
Line 1, characters 14-19:
1 | type t = C of int8#c;;
                  ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C : int8#c -> t;;
[%%expect.error {|
Line 1, characters 13-18:
1 | type t = C : int8#c -> t;;
                 ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

(* Syntax: int8# c
   Interpreted as type application of [c] to [int8#].
*)
type t = int8# c;;
[%%expect.error {|
Line 1, characters 9-14:
1 | type t = int8# c;;
             ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

let f (_ : int8# c) = ();;
[%%expect.error {|
Line 1, characters 11-16:
1 | let f (_ : int8# c) = ();;
               ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C of int8# c;;
[%%expect.error {|
Line 1, characters 14-19:
1 | type t = C of int8# c;;
                  ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C : int8# c -> t;;
[%%expect.error {|
Line 1, characters 13-18:
1 | type t = C : int8# c -> t;;
                 ^^^^^
Error: This type "int8#" should be an instance of type "('a : value)"
       The layout of int8# is bits8
         because it is the unboxed version of the primitive type int8.
       But the layout of int8# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

(* Syntax: int8 #c
   Interpreted as type application of [#c] to [int8].

   Note that [int8 #c] implicitly binds a type variable,
   so we need to name it with [as] to get some examples to
   typecheck.
*)
type t = int8 #c;;
[%%expect.error {|
Line 1, characters 0-16:
1 | type t = int8 #c;;
    ^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In type "int8 #c as 'a" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type t = C of int8 #c;;
[%%expect.error {|
Line 1, characters 0-21:
1 | type t = C of int8 #c;;
    ^^^^^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In case "C of (int8 #c as 'a)" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type 'a t = (int8 #c as 'a);;
let f (_ : int8 #c) = ();;
type 'a t = C of (int8 #c as 'a);;
type t = C : int8 #c -> t;;
[%%expect.type {|
type 'a t = 'a constraint 'a = int8 #c
val f : int8 #c -> unit
type 'a t = C of 'a constraint 'a = int8 #c
type t = C : int8 #c -> t
|}];;

(* Syntax: int8 # c
   Interpreted as type application of [#c] to [int8].

   Note that [int8 #c] implicitly binds a type variable,
   so we need to name it with [as] to get some examples to
   typecheck.
*)

type t = int8 # c;;
[%%expect.error {|
Line 1, characters 0-17:
1 | type t = int8 # c;;
    ^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In type "int8 #c as 'a" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type t = C of int8 # c;;
[%%expect.error {|
Line 1, characters 0-22:
1 | type t = C of int8 # c;;
    ^^^^^^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In case "C of (int8 #c as 'a)" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;

type 'a t = (int8 # c as 'a);;
let f (_ : int8 # c) = ();;
type 'a t = C of (int8 # c as 'a);;
type t = C : int8 # c -> t;;
[%%expect.type {|
type 'a t = 'a constraint 'a = int8 #c
val f : int8 #c -> unit
type 'a t = C of 'a constraint 'a = int8 #c
type t = C : int8 #c -> t
|}];;

(***************************)
(* Type application: it's a type error, not a parse error. *)

type t = int int8#;;
[%%expect.error {|
Line 1, characters 9-18:
1 | type t = int int8#;;
             ^^^^^^^^^
Error: The type constructor "int8#" expects 0 argument(s),
       but is here applied to 1 argument(s)
|}]
[%%expect.type {|
|}];;

type t = (int, int) int8#;;
[%%expect.error {|
Line 1, characters 9-25:
1 | type t = (int, int) int8#;;
             ^^^^^^^^^^^^^^^^
Error: The type constructor "int8#" expects 0 argument(s),
       but is here applied to 2 argument(s)
|}]
[%%expect.type {|
|}];;
