(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(**************************)
(* Concrete layout errors *)

type t_any : any
type t_void : void

(* Match *)
let () = match (assert false : t_any) with _ -> ()

[%%expect.error {|
File "_", line 1, characters 15-37:
Error: This expression has type t_any but an expression was expected of type
         ('a : '_representable_layout_1)
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because a value of this type is matched against a pattern.
|}]
[%%expect.type {|
|}]

(* Constructor_arg_projection *)
type t = A of t_any
let f (A _) = ()
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: Constructor arguments being projected must be representable.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of a constructor argument being projected.
|}]
[%%expect.type {|
|}]

(* Constructor_arg_assignment *)
let _ = A (assert false)
[%%expect.error {|
File "_", line 1, characters 10-24:
Error: Constructor arguments must be representable.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of a constructor argument being assigned a value.
|}]
[%%expect.type {|
|}]

(* Unannotated_type_parameter *)
type 'a t = 'a
and t2 = t_any t

[%%expect.error {|
File "_", line 1, characters 9-14:
Error: This type t_any should be an instance of type
         ('a : '_representable_layout_2 separable non_null)
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it instantiates an unannotated type parameter of t.
|}]
[%%expect.type {|
|}]

(* Record_projection *)
type t = {a: t_any}
let f (t: t) = t.a
[%%expect.error {|
File "_", line 1, characters 15-18:
Error: Record element types must have a representable layout.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of a field in a record being projected from.
|}]
[%%expect.type {|
|}]

(* Record_assignment *)
let _ = { a = assert false }
[%%expect.error {|
File "_", line 1, characters 14-26:
Error: Values of fields must be representable.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of a field being assigned a value.
|}]
[%%expect.type {|
|}]

(* Let_binding *)
let x: t_any = assert false

[%%expect.error {|
File "_", line 1, characters 4-5:
Error: This pattern matches values of type t_any
       but a pattern was expected which matches values of type
         ('a : '_representable_layout_3)
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of a variable bound by a `let`.
|}]
[%%expect.type {|
|}]

(* Function_argument *)
let f (x: t_any) = ()

[%%expect.error {|
File "_", line 1, characters 6-16:
Error: This pattern matches values of type t_any
       but a pattern was expected which matches values of type
         ('a : '_representable_layout_4)
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
|}]

(* Function_result *)
let f (): t_any = assert false

[%%expect.error {|
File "_", line 1, characters 18-30:
Error: This expression has type t_any but an expression was expected of type
         ('a : '_representable_layout_5)
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because we must know concretely how to return a function result.
|}]
[%%expect.type {|
|}]

(* Structure_item_expression *)
(* See [concrete_struct_item_expr.ml] *)

(* V1_safety_check *)
(* See [concrete_v1_check.ml] *)

(* External_argument *)
external eq : t_any -> 'a -> bool = "%equal"
[%%expect.error {|
File "_", line 1, characters 14-19:
Error: Types in an external must have a representable layout.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of an argument in an external declaration.
|}]
[%%expect.type {|
|}]
(* Shadowed by Function_argument *)

(* External_result *)
external eq : 'a -> 'a -> t_any = "%equal"
[%%expect.error {|
File "_", line 1, characters 26-31:
Error: Types in an external must have a representable layout.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of the result of an external declaration.
|}]
[%%expect.type {|
|}]
(* Shadowed by Function_result *)

(* Statement *)
let _ = (assert false : t_any); ()

[%%expect.warn {|
File "_", line 1, characters 8-30:
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.error {|
File "_", line 1, characters 9-21:
Error: This expression has type t_any but an expression was expected of type
         ('a : '_representable_layout_6)
       because it is in the left-hand side of a sequence
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of a statement.
|}]
[%%expect.type {|
|}]

(* Module_projection *)
type t_any : any
[%%expect.type {|
type t_any : any
|}]

module F(M : sig val x : t_any val y : int end) = struct
  let y = M.y
end
[%%expect.error {|
File "_", line 1, characters 10-13:
Error: This path projects from a module that contains unrepresentable items.
File "_", line 1, characters 17-30:
  x is not representable.
  The layout of t_any is any
    because of the definition of t_any at file "<phrase_16>", line 1, characters 0-16.
  But the layout of t_any must be representable
    because it's the type of an item in a module being projected from.
|}]
[%%expect.type {|
module F :
  functor (M : sig val x : t_any val y : int end) -> sig val y : int end
|}]

(* Module_coercion *)
module type S = sig
  val x : t_any
  val y : int
end

module type U = sig
  val y : int
end

module G (X : U) = struct type u = int end
[%%expect.type {|
module G : functor (X : U) -> sig type u = int end
|}]

module F (M : S) = struct
  (* This checks S <: U *)
  type v = G(M).u
end
[%%expect.error {|
File "_", line 2, characters 11-15:
Error: Modules do not match: sig val x : t_any val y : int end
     is not included in U
     Signatures containing unrepresentable items cannot be
     coerced to other module types.
     x is not representable.
     The layout of t_any is any
       because of the definition of t_any at file "<phrase_16>", line 1, characters 0-16.
     But the layout of t_any must be representable
       because it's the type of an item in a module being coerced.
|}]
[%%expect.type {|
|}]

(* Module_inclusion *)
module F(M : sig val x : t_any end) = struct
  include M
end
[%%expect.error {|
File "_", line 1, characters 2-11:
Error: This module contains unrepresentable items, so it cannot be included.
File "_", line 1, characters 17-30:
  x is not representable.
  The layout of t_any is any
    because of the definition of t_any at file "<phrase_16>", line 1, characters 0-16.
  But the layout of t_any must be representable
    because it's the type of an item in a module being included.
|}]
[%%expect.type {|
|}]

(* Module_open *)
module F(M : sig val x : t_any end) = struct
  open (M : sig val x : t_any end)
end
[%%expect.error {|
File "_", line 1, characters 2-34:
Error: This module contains unrepresentable items, so it cannot be opened.
File "_", line 1, characters 16-29:
  x is not representable.
  The layout of t_any is any
    because of the definition of t_any at file "<phrase_16>", line 1, characters 0-16.
  But the layout of t_any must be representable
    because it's the type of an item in a module being opened.
|}]
[%%expect.type {|
|}]
