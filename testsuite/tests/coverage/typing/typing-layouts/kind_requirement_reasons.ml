(* TEST
 flags = "-extension layouts_alpha -extension comprehensions \
          -extension runtime_metaprogramming -keywords 5.3";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/kind_requirement_reasons.ml, an expect test. *)

(* Kind errors say where each of the two kinds comes from. Each case below
   gives a different reason. [t] is the simplest type that can't be used where
   a representable type is needed. *)

type t : any
[%%expect.type {|
type t : any
|}]


(* The default of an optional argument is projected out of its option, so it
   must be representable. *)
let f ?(x : t = assert false) () = ()
[%%expect.error {|
File "_", line 1, characters 16-28:
Error: This expression has type t but an expression was expected of type
         ('a : '_representable_layout_1)
       The layout of t is any
         because of the definition of t at file "<phrase_0>", line 1, characters 0-12.
       But the layout of t must be representable
         because it's the type of an optional argument default.
|}]


type r = { x : t; y : int }
[%%expect.type {|
type r = { x : t; y : int; }
|}]
let f (r : r) = { r with y = 1 }
[%%expect.error {|
File "_", line 1, characters 16-32:
Error: Values of fields must be representable.
       The layout of t is any
         because of the definition of t at file "<phrase_0>", line 1, characters 0-12.
       But the layout of t must be representable
         because it's the type of a field involved in a functional update.
|}]


(* A block index into a record needs the layout of every field. *)
let f () = (.y)
[%%expect.error {|
File "_", line 1, characters 13-14:
Error: Record element types must have a representable layout.
       The layout of t is any
         because of the definition of t at file "<phrase_0>", line 1, characters 0-12.
       But the layout of t must be representable
         because it's the type of a field in a record type into which a
         block index (idx_imm or idx_mut) is being created.
|}]


(* An expression at the top of a structure is evaluated, so it needs a
   layout. *)
;;
(assert false : t)
[%%expect.error {|
File "_", line 1, characters 0-18:
Error: This expression has type t but an expression was expected of type
         ('a : '_representable_layout_2)
       The layout of t is any
         because of the definition of t at file "<phrase_0>", line 1, characters 0-12.
       But the layout of t must be representable
         because it's the type of an expression in a structure.
|}];;


(* A record projection needs the layout of the record. *)
let f (g : unit -> t) = (g ()).x
[%%expect.error {|
File "_", line 1, characters 24-30:
Error: This expression has type t but an expression was expected of type
         ('a : '_representable_layout_3)
       The layout of t is any
         because of the definition of t at file "<phrase_0>", line 1, characters 0-12.
       But the layout of t must be representable
         because it's the record type used in a projection.
|}]


(* So does a tuple, of each of its elements. *)
let f (g : unit -> t) = (g (), 1)
[%%expect.error {|
File "_", line 1, characters 25-29:
Error: This expression has type t but an expression was expected of type
         ('a : '_representable_layout_4)
       The layout of t is any
         because of the definition of t at file "<phrase_0>", line 1, characters 0-12.
       But the layout of t must be representable
         because it's the type of a tuple element.
|}]


(* The effect bound by an effect case has an abstract type, of kind value. *)
(* CR-someday: "%eff" is not a type argument of itself: the reason
   should say that it is the type of the effect in an effect case. *)
let f g (payload : 'a. 'a Effect.t -> 'a) =
  match g () with
  | x -> x
  | effect e, _ -> let _ : (_ : float64) = payload e in assert false
[%%expect.error {|
File "_", line 3, characters 43-52:
Error: This expression has type %eff but an expression was expected of type
         ('a : float64)
       The layout of %eff is value
         because the type argument of %eff has layout value.
       But the layout of %eff must be a sublayout of float64
         because of the annotation on the wildcard _ at file "<phrase_8>", line 3, characters 27-40.
|}]


(* The kind of a type variable can come from an [implicit_kind]. *)
module M = struct
  [@@@implicit_kind: ('a : float64)]
  let f (x : 'a) : int = x
end
[%%expect.error {|
File "_", line 2, characters 25-26:
Error: The value x has type ('a : float64)
       but an expression was expected of type int
       The layout of int is value non_pointer
         because it is the primitive type int.
       But the layout of int must be a sublayout of float64
         because of the annotation on the implicit kind of type variables named a.
       Note: The layout of immediate is value non_pointer.
|}]


(* Constructing an unboxed record needs its layout. *)
type u = #{ x : t; y : int }
[%%expect.type {|
type u = #{ x : t; y : int; }
|}]
let f () = #{ x = (assert false : t); y = 1 }
[%%expect.error {|
File "_", line 1, characters 14-15:
Error: The unboxed record field x belongs to the type u
       but is mixed here with fields of type
         ('a : '_representable_layout_5 & value_or_null)
       The layout of u is any & value non_pointer
         because of the definition of u at file "<phrase_10>", line 1, characters 0-28.
       But the layout of u must be representable
         because it's the record type used in an assignment.
       Note: The layout of immediate is value non_pointer.
|}]
(* CR-someday lwhite: the record is constructed here, not assigned to, and the
   first line of the error is about the types of the other fields rather than
   the layout of [u]. *)


(* Annotations: on an anonymous type parameter, on a type of a kind, and with
   a custom message. *)
type (_ : float64) t = A : int t
[%%expect.error {|
File "_", line 1, characters 27-30:
Error: This type int should be an instance of type ('a : float64)
       The layout of int is value non_pointer
         because it is the primitive type int.
       But the layout of int must be a sublayout of float64
         because of the annotation on _ in the declaration of the type t.
       Note: The layout of immediate is value non_pointer.
|}]


type t = (type : float64)
[%%expect.type {|
type t = (type : float64)
|}]
type s : value = t
[%%expect.error {|
File "_", line 1, characters 0-18:
Error: The layout of type t is float64
         because of the annotation on the type at file "<phrase_13>", line 1, characters 9-25.
       But the layout of type t must be a value layout
         because of the definition of s at file "<phrase_14>", line 1, characters 0-18.
|}]


let f (x : (_ : value)[@error_message "Custom message"]) : float# = x
[%%expect.error {|
File "_", line 1, characters 68-69:
Error: The value x has type ('a : value)
       but an expression was expected of type float#
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the annotation on the wildcard _ at file "<phrase_15>", line 1, characters 11-22.
         Custom message
|}]


(* The elements iterated over by comprehensions are values. *)
let f (x : float# array) = [| y for y in x |]
[%%expect.error {|
File "_", line 1, characters 41-42:
Error: The value x has type float# array
       but an expression was expected of type 'a array
       because it is in a for-in iterator in an array comprehension
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because it's the element type of an array that is iterated over in a comprehension.
|}]


let f (l : 'a list) = [ (y : (_ : float64)) for y in l ]
[%%expect.error {|
File "_", line 1, characters 25-26:
Error: The value y has type ('a : value)
       but an expression was expected of type ('b : float64)
       The layout of 'a is float64
         because of the annotation on the wildcard _ at file "<phrase_17>", line 1, characters 29-42.
       But the layout of 'a must be a value layout
         because it's the element type of a list that is iterated over in a comprehension.
|}]


(* A definition that binds no variable is referred to by its location. *)
let (f, _) = ((fun (x : (_ : float64)) -> x), ())
[%%expect.type {|
val f : ('a : float64). 'a -> 'a
|}]
let _ = f 1
[%%expect.error {|
File "_", line 1, characters 10-11:
Error: The constant 1 has type int but an expression was expected of type
         ('a : float64)
       The layout of int is value non_pointer
         because it is the primitive type int.
       But the layout of int must be a sublayout of float64
         because of the definition at file "<phrase_18>", line 1, characters 13-49.
       Note: The layout of immediate is value non_pointer.
|}]


(* ['a box] is a boxed value, whatever the layout of ['a]. *)
let f (y : 'a) (x : 'a box) = let _ : ('b : float64) = x in ()
[%%expect.error {|
File "_", line 1, characters 55-56:
Error: The value x has type 'a box but an expression was expected of type
         ('b : float64)
       The layout of 'a box is value
         because it's a boxed type.
       But the layout of 'a box must be a sublayout of float64
         because of the annotation on the type variable 'b.
|}]


#syntax quotations on

let f (x : int expr) = let _ : (_ : float64) = x in ()
[%%expect.error {|
File "_", line 1, characters 47-48:
Error: The value x has type int expr but an expression was expected of type
         ('a : float64)
       The layout of int expr is value
         because it's the type of a quoted expression.
       But the layout of int expr must be a sublayout of float64
         because of the annotation on the wildcard _ at file "<phrase_21>", line 1, characters 31-44.
|}]

