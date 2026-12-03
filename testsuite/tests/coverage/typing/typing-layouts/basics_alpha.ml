(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/basics_alpha.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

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
type t_any_mod_separable : any mod separable
[%%expect.type {|
type t_any_mod_separable : any separable
|}]
type t_value_or_null : value_or_null
[%%expect.type {|
type t_value_or_null : value_or_null
|}]

type void_variant = VV of t_void [@immediate_all_void_constructor]
[%%expect.type {|
type void_variant = VV of t_void [@immediate_all_void_constructor]
|}]
type void_record = {vr_void : t_void; vr_int : int}
[%%expect.type {|
type void_record = { vr_void : t_void; vr_int : int; }
|}]
type void_unboxed_record = { vur_void : t_void } [@@unboxed]
[%%expect.type {|
type void_unboxed_record = { vur_void : t_void; } [@@unboxed]
|}]

;;

(****************************************)
(* Test 6: explicitly polymorphic types *)
type ('a : immediate) t6_imm = T6imm of 'a
[%%expect.type {|
type ('a : immediate) t6_imm = T6imm of 'a
|}]
type ('a : value) t6_val = T6val of 'a
[%%expect.type {|
type 'a t6_val = T6val of 'a
|}]
;;

let o6 = object
  method ignore_imm6 : 'a . 'a -> unit =
    fun a -> let _ = T6imm a in ()
end
[%%expect.error {|
File "_", line 2, characters 4-34:
Error: This method has type 'b -> unit which is less general than
         'a. 'a -> unit
       The layout of 'a is value
         because it is or unifies with an unannotated universal variable.
       But the layout of 'a must be a sublayout of value non_pointer
         because of the definition of t6_imm at file "<phrase_11>", line 1, characters 0-42.
       Note: The layout of immediate is value non_pointer.
|}]
;;

(* CR layouts v1.5: add more tests here once you can annotate these types with
   jkinds.
*)

(*****************************************)
(* Test 7: the jkind check in unify_var *)
type ('a : immediate) t7 = Foo7 of 'a
[%%expect.type {|
type ('a : immediate) t7 = Foo7 of 'a
|}]

type t7' = (int * int) t7
[%%expect.error {|
File "_", line 1, characters 12-21:
Error: This type int * int should be an instance of type ('a : immediate)
       The layout of int * int is value non_float
         because it's a tuple type.
       But the layout of int * int must be a sublayout of value non_pointer
         because of the definition of t7 at file "<phrase_14>", line 1, characters 0-37.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(**********************************************************)
(* Test 8: Polymorphic variants take value args (for now) *)

(* CR layouts: we'll eventually allow non-value arguments to polymorphic
   variants *)
module M8_1 = struct
  type foo1 = [ `Foo1 of int | `Baz1 of t_void | `Bar1 of string ];;
end
[%%expect.error {|
File "_", line 1, characters 40-46:
Error: Polymorphic variant constructor argument types must have layout value.
       The layout of t_void is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of t_void must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]
;;

module M8_2 = struct
  type t = { v : t_void } [@@unboxed]
  type result = V of t [@immediate_all_void_constructor] | I of int

  let foo x =
    match x with
    | `Baz 42 -> I 53
    | `Bar v -> { v }
    | `Bas i -> I i
end
[%%expect.error {|
File "_", line 7, characters 16-21:
Error: This expression should not be a record, the expected type is result
|}]
;;

(* This hits the second linktype in moregen (requires expansion to see it's a
   var) *)
module M10_2 : sig
  val x : string
end = struct
  type ('a : immediate) t = 'a

  let f (x : 'a t) : 'a t = x

  let x = f (assert false)
end
[%%expect.error {|
File "_", lines 2-8, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type ('a : immediate) t = 'a
           val f : ('a : immediate). 'a t -> 'a t
           val x : ('a : immediate). 'a t
         end
       is not included in
         sig val x : string end
       Values do not match:
         val x : ('a : immediate). 'a t
       is not included in
         val x : string
       The type 'a t = ('a : immediate) is not compatible with the type
         string
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of x at file "<phrase_18>", line 7, characters 10-26.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
       File "<phrase_18>", line 1, characters 2-16: Expected declaration
       File "<phrase_18>", line 7, characters 6-7: Actual declaration
|}]

(**************************************************************)
(* Test 11: objects are values and methods take/return values *)
module M11_1 = struct
  type ('a : void) t = { x : int; v : 'a }

  let f t =
    t.v # baz11
end
[%%expect.error {|
File "_", line 4, characters 4-7:
Error: Object types must have layout value.
       The layout of the type of this expression is void
         because of the definition of t at file "<phrase_19>", line 1, characters 2-42.
       But the layout of the type of this expression must be a value layout
         because it's the type of an object.
|}]

module M11_2 = struct
  let foo x = VV (x # getvoid)
end
[%%expect.error {|
File "_", line 1, characters 17-30:
Error: The method call x#getvoid has type ('a : value)
       but an expression was expected of type t_void
       The layout of t_void is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of t_void must be a value layout
         because it's the type of an object field.
|}]
;;

module M11_4 = struct
  val x : < l : t_void >
end
[%%expect.error {|
File "_", line 1, characters 12-22:
Error: Object field types must have layout value.
       The layout of t_void is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of t_void must be a value layout
         because it's the type of an object field.
|}]
;;

module M11_5 = struct
  type 'a t = < l : 'a s >
  and ('a : void) s = 'a
end
[%%expect.error {|
File "_", line 2, characters 2-24:
Error: 
       The layout of 'a s is void
         because of the annotation on 'a in the declaration of the type s.
       But the layout of 'a s must be a value layout
         because it's the type of an object field.
|}]
;;

module M11_6 = struct
  type 'a t = < l : 'a > constraint 'a = t_void
end
[%%expect.error {|
File "_", line 1, characters 36-47:
Error: The type constraints are not consistent.
       Type ('a : value) is not compatible with type t_void
       The layout of t_void is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of t_void must be a value layout
         because it's the type of an object field.
|}]
;;

(*******************************************************************)
(* Test 12: class parameters and bound vars must have jkind value *)

(* Hits `Pcl_let` *)
module M12_1 = struct
  class foo12 v =
    let VV v = v in
    object
      val bar = VV v
    end;;
end
[%%expect.warn {|
File "_", line 2, characters 11-12:
Warning 26 [unused-var]: unused variable v.
|}]
[%%expect.error {|
File "_", line 2, characters 11-12:
Error: The types of variables bound by a 'let' in a class function
       must have layout value. Instead, v's type has layout void.
|}]
;;

(* Hits the Cfk_concrete case of Pcf_val *)
module M12_2 = struct
  class foo v =
    object
      val bar = v.vr_void
    end
end
[%%expect.error {|
File "_", line 3, characters 10-13:
Error: Variables bound in a class must have layout value.
       The layout of bar is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of bar must be a value layout
         because it's the type of a class field.
|}]
;;

(* Hits the Cfk_virtual case of Pcf_val *)
module M12_3 = struct
  class virtual foo =
    object
      val virtual bar : t_void
    end
end
[%%expect.error {|
File "_", line 3, characters 18-21:
Error: Variables bound in a class must have layout value.
       The layout of bar is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of bar must be a value layout
         because it's the type of a class field.
|}]
;;

module type S12_6 = sig
  type ('a : void) t = A of 'a [@immediate_all_void_constructor]

  class ['a] foo :
    'a t ->
    object
      method baz : int
    end
end
[%%expect.error {|
File "_", line 4, characters 4-6:
Error: This type ('a : value) should be an instance of type ('b : void)
       The layout of 'a is value
         because it's a type argument to a class constructor.
       But the layout of 'a must overlap with void
         because of the definition of t at file "<phrase_27>", line 1, characters 2-64.
|}]
;;

module type S12_7 = sig
  class foo :
    object
      val baz : t_void
    end
end
[%%expect.error {|
File "_", line 3, characters 6-22:
Error: Variables bound in a class must have layout value.
       The layout of baz is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of baz must be a value layout
         because it's the type of an instance variable.
|}]
;;

(*************************************************************************)
(* Test 13: built-in type constructors and support for non-value layouts *)

(* lazy *)
type t13 = t_void Lazy.t
[%%expect.error {|
File "_", line 1, characters 11-17:
Error: This type t_void should be an instance of type ('a : value)
       The layout of t_void is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of t_void must be a value layout
         because the type argument of Lazy.t has this layout.
|}]
;;

let x13 (VV v) = lazy v
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The value v has type t_void but an expression was expected of type
         ('a : value)
       The layout of t_void is void
         because of the definition of t_void at file "<phrase_5>", line 1, characters 0-19.
       But the layout of t_void must be a value layout
         because it's the type of a lazy expression.
|}]
;;

(**********************************)
(* Test 21: Non-value unpack body *)
module type M21 = sig end
[%%expect.type {|
module type M21 = sig end
|}]

let f21 () =
  let x : t_void = assert false in
  let _y =
    let (module M) = (module struct end : M21) in
    x
  in
  ()
[%%expect.type {|
val f21 : unit -> unit
|}]
;;

(***************************************************************)
(* Test 22: approx_type catch-all can't be restricted to value *)
type t_void : void
[%%expect.type {|
type t_void : void
|}]

type ('a : void) r = { x : int; y : 'a }
[%%expect.type {|
type ('a : void) r = { x : int; y : 'a; }
|}]

let f () =
  let rec g { x = x ; y = y } : _ r = g { x; y } in
  g (failwith "foo")
[%%expect.type {|
val f : ('a : void). unit -> 'a r
|}]
;;

(******************************************************)
(* Test 33: Externals must have representable types *)
external foo33 : t_any = "foo33"
[%%expect.error {|
File "_", line 1, characters 17-22:
Error: Types in an external must have a representable layout.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of the result of an external declaration.
|}]

let () = while false do (assert false : t_any); done
[%%expect.error {|
File "_", line 1, characters 25-37:
Error: This expression has type t_any but an expression was expected of type
         ('a : '_representable_layout_1)
       because it is in the body of a while-loop
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of a statement.
|}]
[%%expect.warn {|
File "_", line 1, characters 24-46:
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]

let () = for i = 0 to 0 do (assert false : t_any); done
[%%expect.error {|
File "_", line 1, characters 28-40:
Error: This expression has type t_any but an expression was expected of type
         ('a : '_representable_layout_2)
       because it is in the body of a for-loop
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of a statement.
|}]
[%%expect.warn {|
File "_", line 1, characters 27-49:
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
