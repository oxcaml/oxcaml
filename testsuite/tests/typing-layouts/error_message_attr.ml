(* TEST
 include stdlib_upstream_compatible;
 flags = "-extension layouts_alpha";
 oxpect;
*)

module Float_u = Stdlib_upstream_compatible.Float_u

[%%expect.error {|
File "_", line 1, characters 17-43:
Error: Unbound module Stdlib_upstream_compatible
|}]
[%%expect.type {|
|}]

(* Needs a string payload *)

let f (v: float#): ((_ : value)[@error_message]) = v
[%%expect.warn {|
File "_", line 1, characters 31-47:
Warning 47 [attribute-payload]: illegal payload for attribute error_message.
  error_message attribute expects a string argument
File "_", line 1, characters 33-46:
Warning 53 [misplaced-attribute]: the error_message attribute cannot appear in this context
|}]
[%%expect.error {|
File "_", line 1, characters 51-52:
Error: The value v has type float# but an expression was expected of type
         ('a : value)
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the annotation on the wildcard _ at file "<phrase_1>", line 1, characters 20-31.
|}]
[%%expect.type {|
|}]

let f (v: float#): ((_ : value)[@error_message 1]) = v
[%%expect.warn {|
File "_", line 1, characters 31-49:
Warning 47 [attribute-payload]: illegal payload for attribute error_message.
  error_message attribute expects a string argument
File "_", line 1, characters 33-46:
Warning 53 [misplaced-attribute]: the error_message attribute cannot appear in this context
|}]
[%%expect.error {|
File "_", line 1, characters 53-54:
Error: The value v has type float# but an expression was expected of type
         ('a : value)
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the annotation on the wildcard _ at file "<phrase_2>", line 1, characters 20-31.
|}]
[%%expect.type {|
|}]

(* Ltyp_var { name = None; layout } case *)
let f (v: float#): ((_ : value)[@error_message "Custom message"]) = v
[%%expect.error {|
File "_", line 1, characters 68-69:
Error: The value v has type float# but an expression was expected of type
         ('a : value)
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the annotation on the wildcard _ at file "<phrase_3>", line 1, characters 20-31.
         Custom message
|}]
[%%expect.type {|
|}]

let f x =
  ignore ((x : (_ : value)[@error_message "Custom message"]));
  Float_u.to_float x
[%%expect.error {|
File "_", line 2, characters 2-9:
Error: Unbound module Float_u
Hint:    Did you mean Float?
|}]
[%%expect.type {|
|}]

(* Ltyp_var { name = Some name; layout } case *)
module type a = sig
  type ('a : float64) t = 'a
  val f : (('a : value)[@error_message "Custom message"]) -> 'a t
end

[%%expect.error {|
File "_", line 2, characters 61-63:
Error: This type ('a : value) should be an instance of type ('b : float64)
       The layout of 'a is value
         because of the annotation on the type variable 'a.
         Custom message
       But the layout of 'a must overlap with float64
         because of the definition of t at file "<phrase_5>", line 1, characters 2-28.
|}]
[%%expect.type {|
|}]


(* Ltyp_alias { aliased_type; name; layout } case *)

(* First call to [layout_of_annotation] in [transl_type_alias] *)
module type a = sig
  type t : float64
  val f : 'a -> t -> (t as ('a : value)[@error_message "Custom message"])
end
[%%expect.error {|
File "_", line 2, characters 33-38:
Error: Bad layout annotation:
         The layout of t is float64
           because of the definition of t at file "<phrase_6>", line 1, characters 2-18.
         But the layout of t must be a value layout
           because of the annotation on the type variable 'a.
           Custom message
|}]
[%%expect.type {|
|}]

(* Second call to [layout_of_annotation] in the Not_found case
   of [transl_type_alias] *)
module type a = sig
  type t : float64
  val f : t -> (t as ('a : value)[@error_message "Custom message"])
end
[%%expect.error {|
File "_", line 2, characters 22-24:
Error: This alias is bound to type t but is used as an instance of type
         ('a : value)
       The layout of t is float64
         because of the definition of t at file "<phrase_7>", line 1, characters 2-18.
       But the layout of t must be a value layout
         because of the annotation on the type variable 'a.
         Custom message
|}]
[%%expect.type {|
|}]

(* Third call to [layout_of_annotation] in the None case
   of [transl_type_alias] *)
module type a = sig
  type t : float64
  val f : t -> (t as (_ : value)[@error_message "Custom message"])
end
[%%expect.error {|
File "_", line 2, characters 26-31:
Error: Bad layout annotation:
         The layout of t/2 is float64
           because of the definition of t at file "<phrase_8>", line 1, characters 2-18.
         But the layout of t/2 must be a value layout
           because of the annotation on the wildcard _ at file "<phrase_8>", line 2, characters 26-31.
           Custom message
|}]
[%%expect.type {|
|}]

(* Currently it's not possible to attach attributes to Ltyp_poly *)

(* *************************************************************** *)
(* Tests for [@error_message] applied to [Pexp_constraint].
   Seperate implementation from when it's applied to layout annotations. *)

(* Needs a string body *)
let f (x : bool) = (x : int)[@error_message]
[%%expect.warn {|
File "_", line 1, characters 28-44:
Warning 47 [attribute-payload]: illegal payload for attribute error_message.
  error_message attribute expects a string argument
File "_", line 1, characters 30-43:
Warning 53 [misplaced-attribute]: the error_message attribute cannot appear in this context
|}]
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: The value x has type bool but an expression was expected of type int
|}]
[%%expect.type {|
|}]

(* Can only be applied once *)
let f (x : bool) = (x : int)[@error_message "A"][@error_message "B"]
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: The value x has type bool but an expression was expected of type int
       A
|}]
[%%expect.warn {|
File "_", line 1, characters 50-63:
Warning 53 [misplaced-attribute]: the error_message attribute cannot appear in this context
|}]
[%%expect.type {|
|}]

(* Simple test case *)
let f (x : bool) = (x : int)[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: The value x has type bool but an expression was expected of type
         int
       custom message
|}]
[%%expect.type {|
|}]

(* Doesn't work when the type mismatch happens later. This differs from
   the layout annotation case. *)
let f x: bool = (x : int)[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 16-25:
Error: This expression has type int but an expression was expected of type
         bool
|}]
[%%expect.type {|
|}]

(* Doesn't apply when the type error is from elsewhere within the expression *)
let g (x : int) = x
let f (x : bool) = (let y = false in g y : int)[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 39-40:
Error: The value y has type bool but an expression was expected of type int
|}]
[%%expect.type {|
|}]

(* Can be used to enforce layouts but not great *)
let f (x : string) = (x : (_ : immediate))[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The value x has type string but an expression was expected of type
         ('a : immediate)
       custom message
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the annotation on the wildcard _ at file "<phrase_15>", line 1, characters 26-41.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

(* Doesn't apply when the mismatch is deep *)
let f () = (fun (x: int) -> x : string -> string)[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 16-24:
Error: This pattern matches values of type int
       but a pattern was expected which matches values of type string
|}]
[%%expect.type {|
|}]

let f () = (fun (x: int) -> x : string)[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 12-29:
Error: This expression should not be a function, the expected type is
       string
       custom message
|}]
[%%expect.type {|
|}]

(* Same when the function is not declared inline *)
let g (x: int) = x
let f () = (g : (string -> string))[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: The value g has type int -> int but an expression was expected of type
         string -> string
       Type int is not compatible with type string
|}]
[%%expect.type {|
|}]

let g (x: int) = x
let f () = (g : string)[@error_message "custom message"]
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: The value g has type int -> int but an expression was expected of type
         string
       custom message
|}]
[%%expect.type {|
|}]
