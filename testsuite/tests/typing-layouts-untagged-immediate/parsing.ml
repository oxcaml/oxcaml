(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* These tests show how potential ambiguities are resolved
   between the types #c and int#.
*)

(* Basic syntax: int# is an unboxed int. *)
type t = int#;;
let f (_ : int#) = ();;
[%%expect.type {|
type t = int#
val f : int# -> unit
|}];;

type t = C of int#;;
[%%expect.type {|
type t = C of int#
|}];;

type t = C : int# -> t;;
[%%expect.type {|
type t = C : int# -> t
|}];;

(* int# works as an argument to normal type constructors, not just
   classes, even though many of the rest of the tests in this file are concerned
   with classes.
*)
type t = int# list;;
[%%expect.type {|
type t = int# list
|}];;

let f (_ : int# list) = ();;
[%%expect.type {|
val f : int# list -> unit
|}];;

type t = C of int# list;;
[%%expect.type {|
type t = C of int# list
|}];;

type t = C : int# list -> t;;
[%%expect.type {|
type t = C : int# list -> t
|}];;

(* Syntax: int#c
   Interpreted as type application of [c] to [int#].
*)
class ['a] c = object(self)
  method x :'a = assert false
end;;
[%%expect.type {|
class ['a] c : object method x : 'a end
|}];;

type t = int#c;;
[%%expect.error {|
Line 1, characters 9-13:
1 | type t = int#c;;
             ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

let f (_ : int#c) = ();;
[%%expect.error {|
Line 1, characters 11-15:
1 | let f (_ : int#c) = ();;
               ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C of int#c;;
[%%expect.error {|
Line 1, characters 14-18:
1 | type t = C of int#c;;
                  ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C : int#c -> t;;
[%%expect.error {|
Line 1, characters 13-17:
1 | type t = C : int#c -> t;;
                 ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

(* Syntax: int# c
   Interpreted as type application of [c] to [int#].
*)
type t = int# c;;
[%%expect.error {|
Line 1, characters 9-13:
1 | type t = int# c;;
             ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

let f (_ : int# c) = ();;
[%%expect.error {|
Line 1, characters 11-15:
1 | let f (_ : int# c) = ();;
               ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C of int# c;;
[%%expect.error {|
Line 1, characters 14-18:
1 | type t = C of int# c;;
                  ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

type t = C : int# c -> t;;
[%%expect.error {|
Line 1, characters 13-17:
1 | type t = C : int# c -> t;;
                 ^^^^
Error: This type "int#" should be an instance of type "('a : value)"
       The layout of int# is untagged_immediate
         because it is the unboxed version of the primitive type int.
       But the layout of int# must be a value layout
         because it's a type argument to a class constructor.
|}]
[%%expect.type {|
|}];;

(* Syntax: int #c
   Interpreted as type application of [#c] to [int].

   Note that [int #c] implicitly binds a type variable,
   so we need to name it with [as] to get some examples to
   typecheck.
*)
type t = int #c;;
[%%expect.error {|
Line 1, characters 0-15:
1 | type t = int #c;;
    ^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In type "int #c as 'a" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type t = C of int #c;;
[%%expect.error {|
Line 1, characters 0-20:
1 | type t = C of int #c;;
    ^^^^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In case "C of (int #c as 'a)" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type 'a t = (int #c as 'a);;
let f (_ : int #c) = ();;
type 'a t = C of (int #c as 'a);;
type t = C : int #c -> t;;
[%%expect.type {|
type 'a t = 'a constraint 'a = int #c
val f : int #c -> unit
type 'a t = C of 'a constraint 'a = int #c
type t = C : int #c -> t
|}];;

(* Syntax: int # c
   Interpreted as type application of [#c] to [int].

   Note that [int #c] implicitly binds a type variable,
   so we need to name it with [as] to get some examples to
   typecheck.
*)

type t = int # c;;
[%%expect.error {|
Line 1, characters 0-16:
1 | type t = int # c;;
    ^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In type "int #c as 'a" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;
type t = C of int # c;;
[%%expect.error {|
Line 1, characters 0-21:
1 | type t = C of int # c;;
    ^^^^^^^^^^^^^^^^^^^^^
Error: A type variable is unbound in this type declaration.
       In case "C of (int #c as 'a)" the variable "'a" is unbound
|}]
[%%expect.type {|
|}];;

type 'a t = (int # c as 'a);;
let f (_ : int # c) = ();;
type 'a t = C of (int # c as 'a);;
type t = C : int # c -> t;;
[%%expect.type {|
type 'a t = 'a constraint 'a = int #c
val f : int #c -> unit
type 'a t = C of 'a constraint 'a = int #c
type t = C : int #c -> t
|}];;

(***************************)
(* Type application: it's a type error, not a parse error. *)

type t = int int#;;
[%%expect.error {|
Line 1, characters 9-17:
1 | type t = int int#;;
             ^^^^^^^^
Error: The type constructor "int#" expects 0 argument(s),
       but is here applied to 1 argument(s)
|}]
[%%expect.type {|
|}];;

type t = (int, int) int#;;
[%%expect.error {|
Line 1, characters 9-24:
1 | type t = (int, int) int#;;
             ^^^^^^^^^^^^^^^
Error: The type constructor "int#" expects 0 argument(s),
       but is here applied to 2 argument(s)
|}]
[%%expect.type {|
|}];;
