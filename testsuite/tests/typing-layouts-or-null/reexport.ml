(* TEST
 flags = "-w -181";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* CR layouts v3.5: ['a or_null] can't be re-exported normally,
   because users can't define their own [Null]-like constructors. *)
module Or_null = struct
  type ('a : value) t : value_or_null = 'a or_null =
    | Null
    | This of 'a
end
[%%expect.error {|
Lines 2-4, characters 2-16:
2 | ..type ('a : value) t : value_or_null = 'a or_null =
3 |     | Null
4 |     | This of 'a
Error: This variant or record definition does not match that of type
         "'a or_null"
       Their internal representations differ:
       the original definition has a constructor represented as a null pointer.
       Hint: add [@@or_null] or [@@or_null_reexport].
|}]
[%%expect.type {|
|}]

module Or_null = struct
  type ('a : value) t : value_or_null = 'a or_null
end
[%%expect.type {|
module Or_null : sig type 'a t = 'a or_null end
|}]

module Or_null_via_attr = struct
  type ('a : value) t : value_or_null = 'a or_null =
    | Null
    | This of 'a
  [@@or_null]
end
let n = Or_null_via_attr.Null
let t v = Or_null_via_attr.This v
[%%expect.type {|
module Or_null_via_attr :
  sig type 'a t = 'a or_null = Null | This of 'a [@@or_null] end
val n : 'a Or_null_via_attr.t
val t : 'a -> 'a Or_null_via_attr.t
|}]

(* Omitting the type representation leaves constructors unexported. *)

let n = Or_null.Null

[%%expect.error {|
Line 1, characters 8-20:
1 | let n = Or_null.Null
            ^^^^^^^^^^^^
Error: Unbound constructor "Or_null.Null"
|}]
[%%expect.type {|
|}]

let t v = Or_null.This v

[%%expect.error {|
Line 1, characters 10-22:
1 | let t v = Or_null.This v
              ^^^^^^^^^^^^
Error: Unbound constructor "Or_null.This"
|}]
[%%expect.type {|
|}]

(* [@@or_null_reexport] re-exports those constructors. *)

module Or_null = struct
  type ('a : value) t : value_or_null with 'a = 'a or_null [@@or_null_reexport]
end
let n = Or_null.Null
let t v = Or_null.This v
[%%expect.type {|
module Or_null :
  sig type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport] end
val n : 'a Or_null.t
val t : 'a -> 'a Or_null.t
|}]

(* The jkind of [Or_null] is still correctly [immediate_or_null with 'a]. *)
let fail = Or_null.This (Or_null.This 5)

[%%expect.error {|
Line 1, characters 24-40:
1 | let fail = Or_null.This (Or_null.This 5)
                            ^^^^^^^^^^^^^^^^
Error: This constructor has type "'a Or_null.t" = "'a or_null"
       but an expression was expected of type "('b : value)"
       The layout of 'a Or_null.t is value_or_null
         because it is the primitive type or_null.
       But the layout of 'a Or_null.t must be a sublayout of value
         because of the definition of t at line 2, characters 2-79.
|}]
[%%expect.type {|
|}]

(* Type annotations are not required. *)

module Or_null = struct
  type 'a t = 'a or_null [@@or_null_reexport]
end
let fail = Or_null.This (Or_null.This 5)

[%%expect.error {|
Line 4, characters 24-40:
4 | let fail = Or_null.This (Or_null.This 5)
                            ^^^^^^^^^^^^^^^^
Error: This constructor has type "'a Or_null.t" = "'a or_null"
       but an expression was expected of type "('b : value)"
       The layout of 'a Or_null.t is value_or_null
         because it is the primitive type or_null.
       But the layout of 'a Or_null.t must be a sublayout of value
         because of the definition of t at line 2, characters 2-45.
|}]
[%%expect.type {|
module Or_null :
  sig type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport] end
|}]

(* Incorrect annotations still cause errors. *)

type 'a t : value = 'a or_null [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-51:
1 | type 'a t : value = 'a or_null [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "'a or_null" is value_or_null
         because it is the primitive type or_null.
       But the layout of type "'a or_null" must be a sublayout of value
         because of the definition of t at line 1, characters 0-51.
|}]
[%%expect.type {|
|}]

type 'a t : float64 = 'a or_null [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-53:
1 | type 'a t : float64 = 'a or_null [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "'a or_null" is value_or_null
         because it is the primitive type or_null.
       But the layout of type "'a or_null" must be a sublayout of float64
         because of the definition of t at line 1, characters 0-53.
|}]
[%%expect.type {|
|}]

type ('a : float64) t = 'a or_null [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 24-26:
1 | type ('a : float64) t = 'a or_null [@@or_null_reexport]
                            ^^
Error: This type "('a : float64)" should be an instance of type
         "('b : value_maybe_separable)"
       The layout of 'a is float64
         because of the annotation on 'a in the declaration of the type t.
       But the layout of 'a must be a value layout
         because the type argument of or_null has layout value.
|}]
[%%expect.type {|
|}]

(* The behavior here is correct but confusing: ['a] is restricted to [value],
   which is a subjkind of [value_or_null]. *)

module Or_null = struct
  type ('a : value_or_null) t = 'a or_null [@@or_null_reexport]
end
let fail = Or_null.This (Or_null.This 5)

[%%expect.error {|
Line 4, characters 24-40:
4 | let fail = Or_null.This (Or_null.This 5)
                            ^^^^^^^^^^^^^^^^
Error: This constructor has type "'a Or_null.t" = "'a or_null"
       but an expression was expected of type "('b : value_maybe_separable)"
       The layout of 'a Or_null.t is value_or_null
         because it is the primitive type or_null.
       But the layout of 'a Or_null.t must be a sublayout of
           value_maybe_separable
         because of the definition of t at line 2, characters 2-63.
|}]
[%%expect.type {|
module Or_null :
  sig
    type ('a : value_maybe_separable) t = 'a or_null = Null | This of 'a [@@or_null_reexport]
  end
|}]

(* This fails, just as [type t = int option = None | Some of int] would. *)

type t = int or_null [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-41:
1 | type t = int or_null [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "int or_null"
       They have different arities.
|}]
[%%expect.type {|
|}]

(* [@@or_null_reexport] requires a manifest. *)

type 'a t [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-30:
1 | type 'a t [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Invalid reexport declaration.
       Type t must be defined equal to the primitive type or_null.
|}]
[%%expect.type {|
|}]

type 'a both_attrs = 'a or_null [@@or_null] [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-64:
1 | type 'a both_attrs = 'a or_null [@@or_null] [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Invalid [@or_null] declaration:
       it cannot be both [@@or_null] and [@@or_null_reexport].
|}]
[%%expect.type {|
|}]

(* CR layouts v3: This would be nice to accept, but it's somewhat complicated
   to implement. So we won't unless we encounter a use-case. *)
module M : sig
  type 'a t [@@or_null_reexport]
end = struct
  type 'a t = 'a or_null [@@or_null_reexport]
end

[%%expect.error {|
Line 2, characters 2-32:
2 |   type 'a t [@@or_null_reexport]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Invalid reexport declaration.
       Type t must be defined equal to the primitive type or_null.
|}]
[%%expect.type {|
|}]

(* [@@or_null_reexport] forbids explicit representation. *)

type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-63:
1 | type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Invalid reexport declaration.
       Type t must not define an explicit representation.
|}]
[%%expect.type {|
|}]

(* [@@or_null_reexport] requires the type to be equal to ['a null]. *)

type 'a t = 'a option [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-42:
1 | type 'a t = 'a option [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Invalid reexport declaration.
       Type t must be defined equal to the primitive type or_null.
|}]
[%%expect.type {|
|}]

(* [@@or_null_reexport] behaves sanely in corner cases. *)

type 'a t = 'a or_null [@@or_null_reexport]
and t' = int or_null

[%%expect.type {|
type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]
and t' = int or_null
|}]

type 'a t = 'b or_null constraint 'b = int * 'a [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-68:
1 | type 'a t = 'b or_null constraint 'b = int * 'a [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "(int * 'a) or_null"
       Their parameters differ:
       The type "int * 'a" is not equal to the type "'a"
|}]
[%%expect.type {|
|}]

(* [@@or_null_reexport] expands the type on the right. *)

type 'a t1 = 'a or_null [@@or_null_reexport]

type 'a t2 = 'a t1 [@@or_null_reexport]

[%%expect.type {|
type 'a t1 = 'a or_null = Null | This of 'a [@@or_null_reexport]
type 'a t2 = 'a t1 = Null | This of 'a [@@or_null_reexport]
|}]

(* Correct injectivity and variance annotations are accepted. *)

type !'a t = 'a or_null [@@or_null_reexport]

type +'a t = 'a or_null [@@or_null_reexport]

[%%expect.type {|
type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]
type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]
|}]

(* Incorrect variance annotation fails. *)

type -'a t = 'a or_null [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-44:
1 | type -'a t = 'a or_null [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be contravariant,
       but it is covariant.
|}]
[%%expect.type {|
|}]

(* The type's arity must be exactly the same. *)

type ('a, 'b) t = 'b or_null [@@or_null_reexport]

[%%expect.error {|
Line 1, characters 0-49:
1 | type ('a, 'b) t = 'b or_null [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "'b or_null"
       They have different arities.
|}]
[%%expect.type {|
|}]

(* The type parameter must be actually used. *)

type 'a t = int or_null [@@or_null_reexport]
[%%expect.error {|
Line 1, characters 0-44:
1 | type 'a t = int or_null [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "int or_null"
       Their parameters differ:
       The type "int" is not equal to the type "'a"
|}]
[%%expect.type {|
|}]


(* [@@or_null_reexport] handles shadowing correctly. *)

type 'a or_null : value = Null | This of 'a

type 'a t = 'a or_null [@@or_null_reexport]

(* CR layouts v3: this error message is somewhat confusing. *)

[%%expect.error {|
Line 3, characters 0-43:
3 | type 'a t = 'a or_null [@@or_null_reexport]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Invalid reexport declaration.
       Type t must be defined equal to the primitive type or_null.
|}]
[%%expect.type {|
type 'a or_null = Null | This of 'a
|}]

(* Misplaced attribute warnings are not printed in toplevel. *)

let[@or_null_reexport] foo = 5

[%%expect.warn {|
Line 1, characters 5-21:
1 | let[@or_null_reexport] foo = 5
         ^^^^^^^^^^^^^^^^
Warning 53 [misplaced-attribute]: the "or_null_reexport" attribute cannot appear in this context
|}]
[%%expect.type {|
val foo : int
|}]

(* [private] re-export fails. *)

module Or_null = struct
  type ('a : value) t : value_or_null = private 'a or_null [@@or_null_reexport]
end

[%%expect.error {|
Line 2, characters 2-79:
2 |   type ('a : value) t : value_or_null = private 'a or_null [@@or_null_reexport]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Invalid reexport declaration.
       Type t must be defined equal to the primitive type or_null.
|}]
[%%expect.type {|
|}]
