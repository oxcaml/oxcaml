(* TEST
 flags = "-extension layouts_alpha -extension comprehensions";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-err-msg/value.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(***********************)
(* Value layout errors *)
type t_any   : any
[%%expect.type {|
type t_any : any
|}]
type t_value : value
[%%expect.type {|
type t_value
|}]
type t_imm   : immediate
[%%expect.type {|
type t_imm : immediate
|}]
type t_imm64 : immediate64
[%%expect.type {|
type t_imm64 : immediate64
|}]
type t_float64 : float64
[%%expect.type {|
type t_float64 : float64
|}]
type t_void  : void
[%%expect.type {|
type t_void : void
|}]

type void_variant = VV of t_void [@immediate_all_void_constructor]
[%%expect.type {|
type void_variant = VV of t_void [@immediate_all_void_constructor]
|}]
;;

(* Extensible_variant *)
type attr : void = ..
[%%expect.error {|
File "_", line 1, characters 0-21:
Error: The layout of type attr is value non_float
         because it's an extensible variant type.
       But the layout of type attr must be a sublayout of void
         because of the annotation on the declaration of the type attr.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* Row_variable *)
(* Unable to produce this error *)

(* Polymorphic_variant *)
type ('a: void) t = 'a
[%%expect.type {|
type ('a : void) t = 'a
|}]
let f (x: [`A of int | `B]): 'a t = x
[%%expect.error {|
File "_", line 1, characters 36-37:
Error: The value x has type [ `A of int | `B ]
       but an expression was expected of type 'a t = ('a : void)
       The layout of [ `A of int | `B ] is value non_float
         because it's a polymorphic variant type.
       But the layout of [ `A of int | `B ] must be a sublayout of void
         because of the definition of t at file "<phrase_8>", line 1, characters 0-22.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* Tfield *)
(* Unable to produce this error *)

(* Tnil *)
(* Unable to produce this error *)

(* First_class_module *)
type ('a: void) t = 'a
[%%expect.type {|
type ('a : void) t = 'a
|}]
module type X_int = sig val x : int end
[%%expect.type {|
module type X_int = sig val x : int end
|}]
module Three : X_int = struct let x = 3 end
[%%expect.type {|
module Three : X_int
|}]
let f (): 'a t = (module Three : X_int)
[%%expect.error {|
File "_", line 1, characters 17-39:
Error: This expression has type (module X_int)
       but an expression was expected of type 'a t = ('a : void)
       The layout of (module X_int) is value non_float
         because it's a first-class module type.
       But the layout of (module X_int) must be a sublayout of void
         because of the definition of t at file "<phrase_10>", line 1, characters 0-22.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* Default_type_jkind *)
type ('a : immediate) t2 = {a: 'a} and t3 = t t2 and t
[%%expect.error {|
File "_", line 1, characters 49-54:
Error: 
       The layout of t is value
         because an abstract type has the value layout by default.
       But the layout of t must be a sublayout of value non_pointer
         because of the annotation on 'a in the declaration of the type t2.
       Note: The layout of immediate is value non_pointer.
|}]
;;

(* Float_record_field *)
(* The type is restricted to float which always has layout value.
   Can't generate an error *)

(* Existential_type_variable *)
(* See [gadt_existential.ml] *)

(* Array_comprehension_element *)
let f (x : t_float64) = [| x for i = 0 to 1 |]
[%%expect.warn {|
File "_", line 1, characters 24-46:
Warning 26 [unused-var]: unused variable i.
|}]
[%%expect.error {|
File "_", line 1, characters 27-28:
Error: The value x has type t_float64 but an expression was expected of type
         ('a : value_or_null)
       The layout of t_float64 is float64
         because of the definition of t_float64 at file "<phrase_4>", line 1, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the element type of array comprehension.
|}]
;;

(* Class_term_argument *)
class foo (x : t_float64) =
  object end
[%%expect.error {|
File "_", line 1, characters 10-25:
Error: This pattern matches values of type t_float64
       but a pattern was expected which matches values of type ('a : value)
       The layout of t_float64 is float64
         because of the definition of t_float64 at file "<phrase_4>", line 1, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a term-level argument to a class constructor.
|}]
;;

(* Captured_in_object *)
let f (m1 : t_float64) = object
  val f = fun () -> m1
end
[%%expect.error {|
File "_", line 1, characters 20-22:
Error: m1 must have a type of layout value because it is captured by an object.
       The layout of t_float64 is float64
         because of the definition of t_float64 at file "<phrase_4>", line 1, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a variable captured in an object.
|}]
;;
