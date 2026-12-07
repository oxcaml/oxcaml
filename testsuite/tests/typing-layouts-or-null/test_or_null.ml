(* TEST
 flags = "-w -181";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a : value) t : value_or_null = 'a or_null [@@or_null_reexport]

[%%expect.type {|
type 'a t = 'a or_null = Null | This of 'a [@@or_null_reexport]
|}]

module Test_with_any = struct
  type ('a : any) t : value_or_null = 'a or_null [@@or_null_reexport]
end
(* Ideally the above would simply fail. Test that at least we don't actually
   allow ['a] to have kind [any] *)
[%%expect.type {|
module Test_with_any :
  sig
    type ('a : value_maybe_separable) t = 'a or_null = Null | This of 'a [@@or_null_reexport]
  end
|}]

let to_option (x : 'a or_null) =
  match x with
  | Null -> None
  | This x -> Some x

[%%expect.type {|
val to_option : 'a or_null -> 'a option
|}]

let of_option (x : 'a option) =
  match x with
  | None -> Null
  | Some x -> This x

[%%expect.type {|
val of_option : 'a option -> 'a t
|}]

let pi = This 3.14

[%%expect.type {|
val pi : float t
|}]

let pi' =
  let value = This 3.14 in
  value

[%%expect.type {|
val pi' : float t
|}]

type myrec = { x : int; y : int or_null }

[%%expect.type {|
type myrec = { x : int; y : int or_null; }
|}]

let fst { x; y } = x

[%%expect.type {|
val fst : myrec -> int
|}]

let snd { x; y } = y

[%%expect.type {|
val snd : myrec -> int or_null
|}]

let snd' (a : myrec) = a.y

[%%expect.type {|
val snd' : myrec -> int or_null
|}]

let mk n = { x = n; y = This n }

[%%expect.type {|
val mk : int -> myrec
|}]

let test =
  let a = mk 4 in
  let a' = { a with y = Null } in
  a'.y

[%%expect.type {|
val test : int or_null
|}]

let mytup = (4, This 5)

[%%expect.type {|
val mytup : int * int t
|}]

type mytup' = int * int t

[%%expect.type {|
type mytup' = int * int t
|}]

type nested = int or_null or_null

[%%expect.error {|
Line 1, characters 14-25:
1 | type nested = int or_null or_null
                  ^^^^^^^^^^^
Error: This type "int or_null" should be an instance of type
         "('a : value_maybe_separable)"
       The layout of int or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of int or_null must be a sublayout of
           value_maybe_separable
         because the type argument of or_null has layout value.
|}]
[%%expect.type {|
|}]

let should_fail = This (This 5)

[%%expect.error {|
Line 1, characters 23-31:
1 | let should_fail = This (This 5)
                           ^^^^^^^^
Error: This constructor has type "'a t" = "'a or_null"
       but an expression was expected of type "('b : value)"
       The layout of 'a t is value_or_null
         because it is the primitive type or_null.
       But the layout of 'a t must be a sublayout of value
         because of the definition of t at line 1, characters 0-69.
|}]
[%%expect.type {|
|}]

let should_also_fail = This Null

[%%expect.error {|
Line 1, characters 28-32:
1 | let should_also_fail = This Null
                                ^^^^
Error: The constructor "Null" has type "'a t" = "'a or_null"
       but an expression was expected of type "('b : value)"
       The layout of 'a t is value_or_null
         because it is the primitive type or_null.
       But the layout of 'a t must be a sublayout of value
         because of the definition of t at line 1, characters 0-69.
|}]
[%%expect.type {|
|}]

let mk' n = `Foo (This n)

[%%expect.type {|
val mk' : 'a -> [> `Foo of 'a t ]
|}]

module type S = sig
  type a = float or_null

  val x : a
  val f : float -> a
  val g : a -> float
end

[%%expect.type {|
module type S =
  sig
    type a = float or_null
    val x : a
    val f : float -> a
    val g : a -> float
  end
|}]

module M : S with type a = float t = struct
  type a = float or_null

  let x = This 3.14
  let f x = This x
  let g = function
    | This x -> x
    | Null -> 0.
end

[%%expect.type {|
module M :
  sig type a = float t val x : a val f : float -> a val g : a -> float end
|}]

external this : 'a -> 'a or_null = "%identity"

[%%expect.type {|
external this : 'a -> 'a or_null = "%identity"
|}]

external unsafe_get : 'a or_null -> 'a = "%identity"

[%%expect.type {|
external unsafe_get : 'a or_null -> 'a = "%identity"
|}]

let should_work = [| Null; This 5 |]

[%%expect.type {|
val should_work : int t array
|}]

let should_fail = [| This 5.; Null |]

[%%expect.error {|
Line 1, characters 26-28:
1 | let should_fail = [| This 5.; Null |]
                              ^^
Error: The constant "5." has type "float" but an expression was expected of type
         "('a : value non_float)"
       The layout of float is value
         because it is the primitive type float.
       But the layout of float must be a sublayout of value non_float
         because it's the type of an array element.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type should_work = string or_null array

[%%expect.type {|
type should_work = string or_null array
|}]

type should_fail = float or_null array

[%%expect.error {|
Line 1, characters 19-32:
1 | type should_fail = float or_null array
                       ^^^^^^^^^^^^^
Error: This type "float or_null" should be an instance of type
         "('a : any separable)"
       The layout of float or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of float or_null must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
|}]

let null_list = [ Null; This 5 ]

[%%expect.type {|
val null_list : int t list
|}]

type null_list = float or_null list

[%%expect.type {|
type null_list = float or_null list
|}]

(* Immutable arrays should work the same as mutable: *)

let should_work = [: Null; This 'a' :]

[%%expect.type {|
val should_work : char t iarray
|}]


let should_fail = [: Null; This 5. :]

[%%expect.error {|
Line 1, characters 32-34:
1 | let should_fail = [: Null; This 5. :]
                                    ^^
Error: The constant "5." has type "float" but an expression was expected of type
         "('a : value non_float)"
       The layout of float is value
         because it is the primitive type float.
       But the layout of float must be a sublayout of value non_float
         because it's the type of an array element.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type should_work = exn or_null array

[%%expect.type {|
type should_work = exn or_null array
|}]

type should_fail = float or_null array

[%%expect.error {|
Line 1, characters 19-32:
1 | type should_fail = float or_null array
                       ^^^^^^^^^^^^^
Error: This type "float or_null" should be an instance of type
         "('a : any separable)"
       The layout of float or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of float or_null must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
|}]

(* CR layouts v3: object fields should accept null, but it's low priority. *)
type object_with_null = < x : int or_null; .. >

[%%expect.error {|
Line 1, characters 26-42:
1 | type object_with_null = < x : int or_null; .. >
                              ^^^^^^^^^^^^^^^^
Error: Object field types must have layout value.
       The layout of "int or_null" is value_or_null
         because it is the primitive type or_null.
       But the layout of "int or_null" must be a sublayout of value
         because it's the type of an object field.
|}]
[%%expect.type {|
|}]

(* CR layouts v3: instance variables should accept null, but it's low priority. *)
class a_with_null =
  object
    val x = Null
  end

[%%expect.error {|
Line 3, characters 8-9:
3 |     val x = Null
            ^
Error: Variables bound in a class must have layout value.
       The layout of x is value_or_null
         because it is the primitive type or_null.
       But the layout of x must be a sublayout of value
         because it's the type of a class field.
|}]
[%%expect.type {|
|}]

(* [or_null] in unboxed types *)

type unboxed_rec = { field : int or_null } [@@unboxed]

[%%expect.type {|
type unboxed_rec = { field : int or_null; } [@@unboxed]
|}]

let unboxed_null = { field = Null }

[%%expect.type {|
val unboxed_null : unboxed_rec
|}]

let unboxed_some = { field = This 42 }

[%%expect.type {|
val unboxed_some : unboxed_rec
|}]

let get_field (r : unboxed_rec) = r.field

[%%expect.type {|
val get_field : unboxed_rec -> int or_null
|}]

type unboxed_var = Wrap of int or_null [@@unboxed]

[%%expect.type {|
type unboxed_var = Wrap of int or_null [@@unboxed]
|}]

let var_null = Wrap Null

[%%expect.type {|
val var_null : unboxed_var
|}]

let var_some = Wrap (This 99)

[%%expect.type {|
val var_some : unboxed_var
|}]

let unwrap = function
  | Wrap x -> x

[%%expect.type {|
val unwrap : unboxed_var -> int or_null
|}]

type (_, _) fail = Fail : 'a or_null -> ('a, 'a or_null) fail [@@unboxed]
[%%expect.error {|
Line 1, characters 45-55:
1 | type (_, _) fail = Fail : 'a or_null -> ('a, 'a or_null) fail [@@unboxed]
                                                 ^^^^^^^^^^
Error: This type "'a or_null" should be an instance of type "('b : value)"
       The layout of 'a or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of 'a or_null must be a sublayout of value
         because it instantiates an unannotated type parameter of fail,
         chosen to have layout value.
|}]
[%%expect.type {|
|}]

type (_, _ : value_or_null) gadt = Gadt : 'a or_null -> ('a, 'a or_null) gadt [@@unboxed]

[%%expect.type {|
type (_, _ : value_or_null) gadt = Gadt : 'a or_null -> ('a, 'a or_null) gadt [@@unboxed]
|}]

let gadt_null = Gadt Null

[%%expect.type {|
val gadt_null : ('a, 'a or_null) gadt
|}]

let gadt_some = Gadt (This 42)

[%%expect.type {|
val gadt_some : (int, int or_null) gadt
|}]

let unwrap_gadt : type a. (a, a or_null) gadt -> a or_null = function
  | Gadt x -> x

[%%expect.type {|
val unwrap_gadt : ('a, 'a or_null) gadt -> 'a or_null
|}]

let should_fail_unboxed_rec = This { field = Null }

[%%expect.error {|
Line 1, characters 35-51:
1 | let should_fail_unboxed_rec = This { field = Null }
                                       ^^^^^^^^^^^^^^^^
Error: This expression has type "unboxed_rec"
       but an expression was expected of type "('a : value)"
       The layout of unboxed_rec is value_or_null
         because of the definition of unboxed_rec at line 1, characters 0-54.
       But the layout of unboxed_rec must be a sublayout of value
         because of the definition of t at line 1, characters 0-69.
|}]
[%%expect.type {|
|}]

let should_fail_unboxed_var = This (Wrap Null)

[%%expect.error {|
Line 1, characters 35-46:
1 | let should_fail_unboxed_var = This (Wrap Null)
                                       ^^^^^^^^^^^
Error: This constructor has type "unboxed_var"
       but an expression was expected of type "('a : value)"
       The layout of unboxed_var is value_or_null
         because of the definition of unboxed_var at line 1, characters 0-50.
       But the layout of unboxed_var must be a sublayout of value
         because of the definition of t at line 1, characters 0-69.
|}]
[%%expect.type {|
|}]

let should_fail_unboxed_gadt = This (Gadt Null)

[%%expect.error {|
Line 1, characters 36-47:
1 | let should_fail_unboxed_gadt = This (Gadt Null)
                                        ^^^^^^^^^^^
Error: This constructor has type "('a, 'a or_null) gadt"
       but an expression was expected of type "('b : value)"
       The layout of ('a, 'a or_null) gadt is value_or_null
         because of the definition of gadt at line 1, characters 0-89.
       But the layout of ('a, 'a or_null) gadt must be a sublayout of value
         because of the definition of t at line 1, characters 0-69.
|}]
[%%expect.type {|
|}]

type t : immediate_or_null & immediate = #(int or_null * int)
[%%expect.type {|
type t = #(int or_null * int)
|}]

type bad : immediate & immediate = #(int or_null * int)
[%%expect.error {|
Line 1, characters 0-55:
1 | type bad : immediate & immediate = #(int or_null * int)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "#(int or_null * int)" is
           value_or_null non_pointer & value non_pointer
         because it is an unboxed tuple.
       But the layout of type "#(int or_null * int)" must be a sublayout of
           value non_pointer & value non_pointer
         because of the definition of bad at line 1, characters 0-55.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : immediate_or_null
end = struct
  type t = int or_null
end
[%%expect.type {|
module M : sig type t : immediate_or_null end
|}]

module M : sig
  type t : immediate_or_null & immediate
end = struct
  type t = #(int or_null * int)
end
[%%expect.type {|
module M : sig type t : immediate_or_null & immediate end
|}]
