(* TEST
 flags = "-extension layouts_alpha -extension comprehensions";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(***********************)
(* Value layout errors *)

type t_any   : any
type t_value : value
type t_imm   : immediate
type t_imm64 : immediate64
type t_float64 : float64
type t_void  : void

type void_variant = VV of t_void [@immediate_all_void_constructor]
[%%expect.type {|
type t_any : any
type t_value
type t_imm : immediate
type t_imm64 : immediate64
type t_float64 : float64
type t_void : void
type void_variant = VV of t_void [@immediate_all_void_constructor]
|}];;

(* Class_let_binding *)
let f (): t_float64 = assert false
class foo () =
  let v = f () in
  object end;;
[%%expect.error {|
Line 3, characters 6-7:
3 |   let v = f () in
          ^
Error: The types of variables bound by a 'let' in a class function
       must have layout value. Instead, v's type has layout float64.
|}]
[%%expect.warn {|
Line 3, characters 6-7:
3 |   let v = f () in
          ^
Warning 26 [unused-var]: unused variable "v".
|}]
[%%expect.type {|
val f : unit -> t_float64
|}];;

(* Tuple_element *)
type t = t_any * t_any
[%%expect.type {|
type t = t_any * t_any
|}];;

(* Probe *)
(* See [probe.ml] *)

(* Object *)
let f: ('a : void) -> 'b = fun x -> x # baz
[%%expect.error {|
Line 1, characters 36-37:
1 | let f: ('a : void) -> 'b = fun x -> x # baz
                                        ^
Error: Object types must have layout value.
       The layout of the type of this expression is void
         because of the annotation on the type variable 'a.
       But the layout of the type of this expression must be a value layout
         because it's the type of an object.
|}]
[%%expect.type {|
|}];;

(* Instance_variable *)
module type S = sig
  class foo :
    object
      val baz : t_void
    end
end;;
[%%expect.error {|
Line 4, characters 6-22:
4 |       val baz : t_void
          ^^^^^^^^^^^^^^^^
Error: Variables bound in a class must have layout value.
       The layout of baz is void
         because of the definition of t_void at line 6, characters 0-19.
       But the layout of baz must be a value layout
         because it's the type of an instance variable.
|}]
[%%expect.type {|
|}];;

(* Object_field *)
let f x: t_void = x # baz
[%%expect.error {|
Line 1, characters 18-25:
1 | let f x: t_void = x # baz
                      ^^^^^^^
Error: The method call "x#baz" has type "('a : value)"
       but an expression was expected of type "t_void"
       The layout of t_void is void
         because of the definition of t_void at line 6, characters 0-19.
       But the layout of t_void must be a value layout
         because it's the type of an object field.
|}]
[%%expect.type {|
|}];;

(* Class_field *)
class foo () =
  object
    val bar: t_void = assert false
  end
[%%expect.error {|
Line 3, characters 8-11:
3 |     val bar: t_void = assert false
            ^^^
Error: Variables bound in a class must have layout value.
       The layout of bar is void
         because of the definition of t_void at line 6, characters 0-19.
       But the layout of bar must be a value layout
         because it's the type of a class field.
|}]
[%%expect.type {|
|}];;

(* Boxed_record *)
type r : void = {a:string}
[%%expect.error {|
Line 1, characters 0-26:
1 | type r : void = {a:string}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "r" is value non_float
         because it's a boxed record type.
       But the layout of type "r" must be a sublayout of void
         because of the annotation on the declaration of the type r.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}];;

(* Boxed_variant *)
type v : void = A of t_value
[%%expect.error {|
Line 1, characters 0-28:
1 | type v : void = A of t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "v" is value non_float
         because it's a boxed variant type.
       But the layout of type "v" must be a sublayout of void
         because of the annotation on the declaration of the type v.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}];;

(* Extensible_variant *)
type attr : void = ..
[%%expect.error {|
Line 1, characters 0-21:
1 | type attr : void = ..
    ^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "attr" is value non_float
         because it's an extensible variant type.
       But the layout of type "attr" must be a sublayout of void
         because of the annotation on the declaration of the type attr.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

(* Primitive *)
let f : unit -> ('a : void) = fun () -> "abc"
[%%expect.error {|
Line 1, characters 40-45:
1 | let f : unit -> ('a : void) = fun () -> "abc"
                                            ^^^^^
Error: This constant has type "string" but an expression was expected of type
         "('a : void)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of void
         because of the annotation on the type variable 'a.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}];;

(* Type_argument *)
let f (x: t_void Lazy.t) = x
[%%expect.error {|
Line 1, characters 10-16:
1 | let f (x: t_void Lazy.t) = x
              ^^^^^^
Error: This type "t_void" should be an instance of type "('a : value)"
       The layout of t_void is void
         because of the definition of t_void at line 6, characters 0-19.
       But the layout of t_void must be a value layout
         because the type argument of Lazy.t has this layout.
|}]
[%%expect.type {|
|}];;

(* Tuple *)
let f : unit -> ('a : void) = fun () -> (1,2)
[%%expect.error {|
Line 1, characters 40-45:
1 | let f : unit -> ('a : void) = fun () -> (1,2)
                                            ^^^^^
Error: This expression has type "'b * 'c"
       but an expression was expected of type "('a : void)"
       The layout of 'a * 'b is value non_float
         because it's a tuple type.
       But the layout of 'a * 'b must be a sublayout of void
         because of the annotation on the type variable 'a.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}];;

(* Row_variable *)
(* Unable to produce this error *)

(* Polymorphic_variant *)
type ('a: void) t = 'a
let f (x: [`A of int | `B]): 'a t = x
[%%expect.error {|
Line 2, characters 36-37:
2 | let f (x: [`A of int | `B]): 'a t = x
                                        ^
Error: The value "x" has type "[ `A of int | `B ]"
       but an expression was expected of type "'a t" = "('a : void)"
       The layout of [ `A of int | `B ] is value non_float
         because it's a polymorphic variant type.
       But the layout of [ `A of int | `B ] must be a sublayout of void
         because of the definition of t at line 1, characters 0-22.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
type ('a : void) t = 'a
|}]

(* Arrow *)
type ('a: void) t = 'a
let f (x : int -> int): 'a t = x
[%%expect.error {|
Line 2, characters 31-32:
2 | let f (x : int -> int): 'a t = x
                                   ^
Error: The value "x" has type "int -> int" but an expression was expected of type
         "'a t" = "('a : void)"
       The layout of int -> int is value non_float
         because it's a function type.
       But the layout of int -> int must be a sublayout of void
         because of the definition of t at line 1, characters 0-22.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
type ('a : void) t = 'a
|}]

(* Tfield *)
(* Unable to produce this error *)

(* Tnil *)
(* Unable to produce this error *)

(* First_class_module *)
type ('a: void) t = 'a
module type X_int = sig val x : int end;;
module Three : X_int = struct let x = 3 end;;
let f (): 'a t = (module Three : X_int)
[%%expect.error {|
Line 4, characters 17-39:
4 | let f (): 'a t = (module Three : X_int)
                     ^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(module X_int)"
       but an expression was expected of type "'a t" = "('a : void)"
       The layout of (module X_int) is value non_float
         because it's a first-class module type.
       But the layout of (module X_int) must be a sublayout of void
         because of the definition of t at line 1, characters 0-22.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
type ('a : void) t = 'a
module type X_int = sig val x : int end
module Three : X_int
|}]

(* Separability_check *)
(* Only used within [Result.is_error] and not thrown as an exception *)

(* Univar *)
let f: 'a. 'a -> ('b : void) = fun x -> x
[%%expect.error {|
Line 1, characters 40-41:
1 | let f: 'a. 'a -> ('b : void) = fun x -> x
                                            ^
Error: The value "x" has type "('a : value)"
       but an expression was expected of type "('b : void)"
       The layout of 'b is void
         because of the annotation on the type variable 'b.
       But the layout of 'b must be a value layout
         because it is or unifies with an unannotated universal variable.
|}]
[%%expect.type {|
|}];;

(* Polymorphic_variant_field *)
let f (x : t_float64) = `A x;;
[%%expect.error {|
Line 1, characters 27-28:
1 | let f (x : t_float64) = `A x;;
                               ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value_or_null)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 5, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]
[%%expect.type {|
|}];;

(* Default_type_jkind *)
type ('a : immediate) t2 = {a: 'a} and t3 = t t2 and t
[%%expect.error {|
Line 1, characters 49-54:
1 | type ('a : immediate) t2 = {a: 'a} and t3 = t t2 and t
                                                     ^^^^^
Error:
       The layout of t is value
         because an abstract type has the value layout by default.
       But the layout of t must be a sublayout of value non_pointer
         because of the annotation on 'a in the declaration of the type t2.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}];;

(* Float_record_field *)
(* The type is restricted to float which always has layout value.
   Can't generate an error *)

(* Existential_type_variable *)
(* See [gadt_existential.ml] *)

(* Array_comprehension_element *)
let f (x : t_float64) = [| x for i = 0 to 1 |]
[%%expect.error {|
Line 1, characters 27-28:
1 | let f (x : t_float64) = [| x for i = 0 to 1 |]
                               ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value_or_null)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 5, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the element type of array comprehension.
|}]
[%%expect.warn {|
Line 1, characters 24-46:
1 | let f (x : t_float64) = [| x for i = 0 to 1 |]
                            ^^^^^^^^^^^^^^^^^^^^^^
Warning 26 [unused-var]: unused variable "i".
|}]
[%%expect.type {|
|}];;

(* Lazy_expression *)
let f (x : t_float64) = lazy x
[%%expect.error {|
Line 1, characters 29-30:
1 | let f (x : t_float64) = lazy x
                                 ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 5, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a lazy expression.
|}]
[%%expect.type {|
|}];;

(* Class_type_argument *)
module M = struct
  type ('a : void) t

  class virtual ['a] foo =
    object
      val virtual baz : 'a t
    end
end
[%%expect.error {|
Line 6, characters 24-26:
6 |       val virtual baz : 'a t
                            ^^
Error: This type "('a : value)" should be an instance of type "('b : void)"
       The layout of 'a is value
         because it's a type argument to a class constructor.
       But the layout of 'a must overlap with void
         because of the definition of t at line 2, characters 2-20.
|}]
[%%expect.type {|
|}];;

(* Class_term_argument *)
class foo (x : t_float64) =
  object end;;
[%%expect.error {|
Line 1, characters 10-25:
1 | class foo (x : t_float64) =
              ^^^^^^^^^^^^^^^
Error: This pattern matches values of type "t_float64"
       but a pattern was expected which matches values of type "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 5, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a term-level argument to a class constructor.
|}]
[%%expect.type {|
|}];;

(* Debug_printer_argument *)
(* See [debug_printer.ml] *)

(* V1_safety_check *)
type t = {a: t_void; b: int}
let f (x: t) = match x with | {a; b} -> a
[%%expect.type {|
type t = { a : t_void; b : int; }
val f : t -> t_void
|}]

(* Captured_in_object *)
let f (m1 : t_float64) = object
  val f = fun () -> m1
end;;
[%%expect.error {|
Line 2, characters 20-22:
2 |   val f = fun () -> m1
                        ^^
Error: "m1" must have a type of layout value because it is captured by an object.
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 5, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a variable captured in an object.
|}]
[%%expect.type {|
|}];;

(* Unknown *)
(* Unable to produce this error *)
