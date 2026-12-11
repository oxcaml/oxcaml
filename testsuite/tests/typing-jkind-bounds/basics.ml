(* TEST
 flags = "-extension small_numbers -no-ikinds -w -181-220";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(******************)
(* Test 1: Syntax *)

(* The syntax tests below spell out kind abbreviations in full, including
   deliberately redundant modifiers; silence the warning for this section. *)
[@@@warning "-211"]
[%%expect.type {|
|}]

type 'a list : immutable_data with 'a

[%%expect.type {|
type 'a list : immutable_data with 'a
|}]

type ('a, 'b) either : immutable_data with 'a * 'b

[%%expect.type {|
type ('a, 'b) either : immutable_data with 'a with 'b
|}]

type 'a gel : kind_of_ 'a mod global

[%%expect.error {|
Line 1, characters 14-25:
1 | type 'a gel : kind_of_ 'a mod global
                  ^^^^^^^^^^^
Error: Unimplemented kind syntax
|}]
[%%expect.type {|
|}]

type 'a t : _

[%%expect.error {|
Line 1, characters 12-13:
1 | type 'a t : _
                ^
Error: Unimplemented kind syntax
|}]
[%%expect.type {|
|}]

kind_ immediate = value non_pointer mod everything

[%%expect.type {|
kind_ immediate = immediate
|}]

kind_ immutable_data =
  value mod many contended portable forkable unyielding immutable stateless
            non_float

[%%expect.warn {|
Line 2, characters 27-35:
2 |   value mod many contended portable forkable unyielding immutable stateless
                               ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by "stateless".

Line 2, characters 17-26:
2 |   value mod many contended portable forkable unyielding immutable stateless
                     ^^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by "immutable".
|}]
[%%expect.type {|
kind_ immutable_data = immutable_data
|}]

kind_ sync_data = value mod many contended portable forkable unyielding
                            stateless non_float

[%%expect.warn {|
Line 1, characters 43-51:
1 | kind_ sync_data = value mod many contended portable forkable unyielding
                                               ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by "stateless".
|}]
[%%expect.type {|
kind_ sync_data = sync_data
|}]

kind_ mutable_data = value mod many portable forkable unyielding stateless
                               non_float

[%%expect.warn {|
Line 1, characters 36-44:
1 | kind_ mutable_data = value mod many portable forkable unyielding stateless
                                        ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by "stateless".
|}]
[%%expect.type {|
kind_ mutable_data = mutable_data
|}]

module type S = sig
  type 'a list : immutable_data with 'a
  type ('a, 'b) either : immutable_data with 'a * 'b
  type 'a gel : kind_of_ 'a mod global
  type 'a t : _
  kind_ immediate = value mod global aliased many sync contended
  kind_ immutable_data = value mod sync contended many
  kind_ immutable = value mod contended
  kind_ data = value mod sync many
end

[%%expect.error {|
Line 4, characters 16-27:
4 |   type 'a gel : kind_of_ 'a mod global
                    ^^^^^^^^^^^
Error: Unimplemented kind syntax
|}]
[%%expect.type {|
|}]

[@@@warning "+211"]
[%%expect.type {|
|}]

(**************************************)
(* Test 2: Subkind relationships hold *)

(* type a : ka
   type b : kb = a
   typechecks iff ka <= kb *)
type a : value
type b : value = a
[%%expect.type {|
type a
type b = a
|}]

type a : value
type b : any = a
[%%expect.type {|
type a
type b = a
|}]

type a : any
type b : value = a
[%%expect.error {|
Line 2, characters 0-18:
2 | type b : value = a
    ^^^^^^^^^^^^^^^^^^
Error: The layout of type "a" is any
         because of the definition of a at line 1, characters 0-12.
       But the layout of type "a" must be a value layout
         because of the definition of b at line 2, characters 0-18.
|}]
[%%expect.type {|
type a : any
|}]

type a : float32
type b : float32 = a
[%%expect.type {|
type a : float32
type b = a
|}]

type a : float32
type b : any = a
[%%expect.type {|
type a : float32
type b = a
|}]

type a : any
type b : float32 = a
[%%expect.error {|
Line 2, characters 0-20:
2 | type b : float32 = a
    ^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "a/2" is any
         because of the definition of a at line 1, characters 0-12.
       But the layout of type "a/2" must be a sublayout of float32
         because of the definition of b at line 2, characters 0-20.
|}]
[%%expect.type {|
type a : any
|}]

type a : float32
type b : word = a
[%%expect.error {|
Line 2, characters 0-17:
2 | type b : word = a
    ^^^^^^^^^^^^^^^^^
Error: The layout of type "a/3" is float32
         because of the definition of a at line 1, characters 0-16.
       But the layout of type "a/3" must be a sublayout of word
         because of the definition of b at line 2, characters 0-17.
|}]
[%%expect.type {|
type a : float32
|}]

type a : value
type b : value = a
[%%expect.type {|
type a
type b = a
|}]

type a : value mod global
type b : value = a
[%%expect.type {|
type a : value mod global
type b = a
|}]

type a : value mod global
type b : value mod global = a
[%%expect.type {|
type a : value mod global
type b = a
|}]

type a : value
type b : value mod global = a
[%%expect.error {|
Line 2, characters 0-29:
2 | type b : value mod global = a
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "a/4" is value
         because of the definition of a at line 1, characters 0-14.
       But the kind of type "a/4" must be a subkind of value mod global
         because of the definition of b at line 2, characters 0-29.
|}]
[%%expect.type {|
type a
|}]

type a : value mod global
type b : any = a
[%%expect.type {|
type a : value mod global
type b = a
|}]

type a : value mod global
type b : float32 = a
[%%expect.error {|
Line 2, characters 0-20:
2 | type b : float32 = a
    ^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "a/5" is value
         because of the definition of a at line 1, characters 0-25.
       But the layout of type "a/5" must be a sublayout of float32
         because of the definition of b at line 2, characters 0-20.
|}]
[%%expect.type {|
type a : value mod global
|}]

type a : value non_pointer mod global many immutable stateless external_
type b : value mod contended = a
[%%expect.type {|
type a : immediate
type b = a
|}]

type a : value mod global contended portable external_
type b : value mod many contended = a
[%%expect.error {|
Line 2, characters 0-37:
2 | type b : value mod many contended = a
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "a/6" is value mod global portable contended external_
         because of the definition of a at line 1, characters 0-54.
       But the kind of type "a/6" must be a subkind of value mod many contended
         because of the definition of b at line 2, characters 0-37.
|}]
[%%expect.type {|
type a : value mod global portable contended external_
|}]

(********************************************************)
(* Test 3: Abbreviation primitives are properly defined *)
(* CR layouts: when we have abbreviations, these tests can become less verbose *)

type a : any
type b : any = a
type c : any
type d : any = c
[%%expect.type {|
type a : any
type b = a
type c : any
type d = c
|}]

type a : value
type b : value = a
type c : value
type d : value = c
[%%expect.type {|
type a
type b = a
type c
type d = c
|}]

type a : void
type b : void = a
type c : void
type d : void = c
[%%expect.type {|
type a : void
type b = a
type c : void
type d = c
|}]

type a : immediate
type b : value non_pointer mod global many immutable stateless external_ = a
type c : value non_pointer mod global many immutable stateless external_
type d : immediate = c
[%%expect.type {|
type a : immediate
type b = a
type c : immediate
type d = c
|}]

type a : immediate64
type b : value non_pointer64 mod global many immutable stateless external64 = a
type c : value non_pointer64 mod global many immutable stateless external64
type d : immediate64 = c
[%%expect.type {|
type a : immediate64
type b = a
type c : immediate64
type d = c
|}]

type a : float64 = float#
type b : float64 mod global many immutable stateless external_ = a
type c : float64 mod global many immutable stateless external_
type d : float64 = c
[%%expect.type {|
type a = float#
type b = a
type c : float64 mod everything
type d = c
|}]

type a : float32 = float32_u
type b : float32 mod global many immutable stateless external_ = a
type c : float32 mod global many immutable stateless external_
type d : float32 = c
[%%expect.type {|
type a = float32_u
type b = a
type c : float32 mod everything
type d = c
|}]

type a : word
type b : word = a
type c : word
type d : word = c
[%%expect.type {|
type a : word
type b = a
type c : word
type d = c
|}]

type a : bits32
type b : bits32 = a
type c : bits32
type d : bits32 = c
[%%expect.type {|
type a : bits32
type b = a
type c : bits32
type d = c
|}]

type a : bits64
type b : bits64 = a
type c : bits64
type d : bits64 = c
[%%expect.type {|
type a : bits64
type b = a
type c : bits64
type d = c
|}]

(****************************************)
(* Test 4: Appropriate types mode cross *)

type t : any mod global many immutable stateless external_ = int
[%%expect.type {|
type t = int
|}]

type t : any mod global many immutable stateless external_ = float#
[%%expect.type {|
type t = float#
|}]

type t : any mod global many immutable stateless external_ = float32_u
[%%expect.type {|
type t = float32_u
|}]

type t : any mod global many immutable stateless external_ = int64_u
[%%expect.type {|
type t = int64_u
|}]

type t : any mod global many immutable stateless external_ = int32_u
[%%expect.type {|
type t = int32_u
|}]

type t : any mod global many immutable stateless external_ = nativeint_u
[%%expect.type {|
type t = nativeint_u
|}]

type t : any mod global many immutable stateless external_ = int8x16#
[%%expect.type {|
type t = int8x16#
|}]

type t : any mod global many immutable stateless external_ = int16x8#
[%%expect.type {|
type t = int16x8#
|}]

type t : any mod global many immutable stateless external_ = int32x4#
[%%expect.type {|
type t = int32x4#
|}]

type t : any mod global many immutable stateless external_ = int64x2#
[%%expect.type {|
type t = int64x2#
|}]

type t : any mod global many immutable stateless external_ = float32x4#
[%%expect.type {|
type t = float32x4#
|}]

type t : any mod global many immutable stateless external_ = float64x2#
[%%expect.type {|
type t = float64x2#
|}]

type indirect_int = int
type t : any mod global many immutable stateless external_ = indirect_int
[%%expect.type {|
type indirect_int = int
type t = indirect_int
|}]

let x : (_ : value mod contended) = 10
[%%expect.type {|
val x : int
|}]

let f (x : nativeint_u) =
  let _ : (_ : word mod portable many aliased) = x in
  ()
[%%expect.type {|
val f : nativeint_u -> unit
|}]

type t_value : value
[%%expect.type {|
type t_value
|}]

type t : any mod global = t_value
[%%expect.error {|
Line 1, characters 0-33:
1 | type t : any mod global = t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t_value" is value
         because of the definition of t_value at line 1, characters 0-20.
       But the kind of type "t_value" must be a subkind of any mod global
         because of the definition of t at line 1, characters 0-33.
|}]
[%%expect.type {|
|}]

type t : any mod aliased = t_value
[%%expect.error {|
Line 1, characters 0-34:
1 | type t : any mod aliased = t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t_value" is value
         because of the definition of t_value at line 1, characters 0-20.
       But the kind of type "t_value" must be a subkind of any mod aliased
         because of the definition of t at line 1, characters 0-34.
|}]
[%%expect.type {|
|}]

type t : any mod many = t_value
[%%expect.error {|
Line 1, characters 0-31:
1 | type t : any mod many = t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t_value" is value
         because of the definition of t_value at line 1, characters 0-20.
       But the kind of type "t_value" must be a subkind of any mod many
         because of the definition of t at line 1, characters 0-31.
|}]
[%%expect.type {|
|}]

type t : any mod contended = t_value
[%%expect.error {|
Line 1, characters 0-36:
1 | type t : any mod contended = t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t_value" is value
         because of the definition of t_value at line 1, characters 0-20.
       But the kind of type "t_value" must be a subkind of any mod contended
         because of the definition of t at line 1, characters 0-36.
|}]
[%%expect.type {|
|}]

type t : any mod portable = t_value
[%%expect.error {|
Line 1, characters 0-35:
1 | type t : any mod portable = t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t_value" is value
         because of the definition of t_value at line 1, characters 0-20.
       But the kind of type "t_value" must be a subkind of any mod portable
         because of the definition of t at line 1, characters 0-35.
|}]
[%%expect.type {|
|}]

type t : any mod external_ = t_value
[%%expect.error {|
Line 1, characters 0-36:
1 | type t : any mod external_ = t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t_value" is value
         because of the definition of t_value at line 1, characters 0-20.
       But the kind of type "t_value" must be a subkind of any mod external_
         because of the definition of t at line 1, characters 0-36.
|}]
[%%expect.type {|
|}]

type ('a : value mod aliased) t = { aliased_field : 'a }
let x = { aliased_field = "string" }
[%%expect.error {|
Line 2, characters 26-34:
2 | let x = { aliased_field = "string" }
                              ^^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "('a : value mod aliased)"
       The kind of string is immutable_data
         because it is the primitive type string.
       But the kind of string must be a subkind of value mod aliased
         because of the definition of t at line 1, characters 0-56.
|}]
[%%expect.type {|
type ('a : value mod aliased) t = { aliased_field : 'a; }
|}]

type t : value mod global
let g (x : t) : ('a : value mod global) = x
[%%expect.type {|
type t : value mod global
val g : t -> t
|}]

type t : value mod many
let g (x : t) : ('a : value mod global) = x
[%%expect.error {|
Line 2, characters 42-43:
2 | let g (x : t) : ('a : value mod global) = x
                                              ^
Error: The value "x" has type "t" but an expression was expected of type
         "('a : value mod global)"
       The kind of t is value mod many
         because of the definition of t at line 1, characters 0-23.
       But the kind of t must be a subkind of value mod global
         because of the annotation on the type variable 'a.
|}]
[%%expect.type {|
type t : value mod many
|}]

type t' : value mod aliased
let f (x : _ as (_ : value mod aliased)) = ()
let g (x : t') = f x
[%%expect.type {|
type t' : value mod aliased
val f : ('a : value mod aliased). 'a -> unit
val g : t' -> unit
|}]

type t : value mod external64
let f (x : _ as (_ : value mod aliased)) = ()
let g (x : t) = f x
[%%expect.error {|
Line 3, characters 18-19:
3 | let g (x : t) = f x
                      ^
Error: The value "x" has type "t" but an expression was expected of type
         "('a : value mod aliased)"
       The kind of t is value mod external64
         because of the definition of t at line 1, characters 0-29.
       But the kind of t must be a subkind of value mod aliased
         because of the definition of f at line 2, characters 6-45.
|}]
[%%expect.type {|
type t : value mod external64
val f : ('a : value mod aliased). 'a -> unit
|}]

module A : sig
  type t : immediate
end = struct
  type t = int
end

type t : immediate = A.t

[%%expect.type {|
module A : sig type t : immediate end
type t = A.t
|}]

module A : sig
  type t : value
end = struct
  type t = int
end

type t : immediate = A.t

[%%expect.error {|
Line 7, characters 0-24:
7 | type t : immediate = A.t
    ^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "A.t" is value
         because of the definition of t at line 2, characters 2-16.
       But the layout of type "A.t" must be a sublayout of value non_pointer
         because of the definition of t at line 7, characters 0-24.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
module A : sig type t end
|}]

type t : value = private int
let f (x : t) : _ as (_ : value mod global) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private int
let f (x : t) : _ as (_ : value mod aliased) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private int
let f (x : t) : _ as (_ : value mod many) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private int
let f (x : t) : _ as (_ : value mod portable) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private int
let f (x : t) : _ as (_ : value mod contended) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private int
let f (x : t) : _ as (_ : value mod external_) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t = private int
let f (x : t) : _ as (_ : value mod global) = x
let f (x : t) : _ as (_ : value mod aliased) = x
let f (x : t) : _ as (_ : value mod many) = x
let f (x : t) : _ as (_ : value mod portable) = x
let f (x : t) : _ as (_ : value mod contended) = x
let f (x : t) : _ as (_ : value mod external_) = x
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = private int
val f : t -> t
val f : t -> t
val f : t -> t
val f : t -> t
val f : t -> t
val f : t -> t
val f : t -> t
|}]

type t : value = private { x : int } [@@unboxed]
let f (x : t) : _ as (_ : value mod global) = x
[%%expect.type {|
type t = private { x : int; } [@@unboxed]
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private { x : int } [@@unboxed]
let f (x : t) : _ as (_ : value mod aliased) = x
[%%expect.type {|
type t = private { x : int; } [@@unboxed]
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private { x : int } [@@unboxed]
let f (x : t) : _ as (_ : value mod many) = x
[%%expect.type {|
type t = private { x : int; } [@@unboxed]
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private { x : int } [@@unboxed]
let f (x : t) : _ as (_ : value mod portable) = x
[%%expect.type {|
type t = private { x : int; } [@@unboxed]
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private { x : int } [@@unboxed]
let f (x : t) : _ as (_ : value mod contended) = x
[%%expect.type {|
type t = private { x : int; } [@@unboxed]
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

type t : value = private { x : int } [@@unboxed]
let f (x : t) : _ as (_ : value mod external_) = x
[%%expect.type {|
type t = private { x : int; } [@@unboxed]
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119 *)

(************************************)
(* Test 5: Mode crossing of records *)

type t : any mod global = { x : string }
[%%expect.error {|
Line 1, characters 0-40:
1 | type t : any mod global = { x : string }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod aliased = { x : string }
[%%expect.error {|
Line 1, characters 0-41:
1 | type t : any mod aliased = { x : string }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod aliased
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod external_ = { x : string }
[%%expect.error {|
Line 1, characters 0-43:
1 | type t : any mod external_ = { x : string }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod external_
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod many = { x : string }
type t : any mod portable = { x : string }
type t : any mod contended = { x : string }
[%%expect.type {|
type t = { x : string; }
type t = { x : string; }
type t = { x : string; }
|}]

type t : any mod many = { x : t_value }
[%%expect.error {|
Line 1, characters 0-39:
1 | type t : any mod many = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod many
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod contended = { x : t_value }
[%%expect.error {|
Line 1, characters 0-44:
1 | type t : any mod contended = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod contended
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod portable = { x : t_value }
[%%expect.error {|
Line 1, characters 0-43:
1 | type t : any mod portable = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod portable
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod many contended portable global = { x : t_value }
[%%expect.error {|
Line 1, characters 0-65:
1 | type t : any mod many contended portable global = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of
           any mod global many portable contended
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type u : immediate
type t : value mod portable many contended = { x : string; y : int; z : u }
[%%expect.type {|
type u : immediate
type t = { x : string; y : int; z : u; }
|}]

type t = { x : string }
let foo : _ as (_ : value mod external_) = { x = "string" }
[%%expect.error {|
Line 2, characters 43-59:
2 | let foo : _ as (_ : value mod external_) = { x = "string" }
                                               ^^^^^^^^^^^^^^^^
Error: This expression has type "t" but an expression was expected of type
         "('a : value mod external_)"
       The kind of t is immutable_data
         because of the definition of t at line 1, characters 0-23.
       But the kind of t must be a subkind of value mod external_
         because of the annotation on the wildcard _ at line 2, characters 20-39.
|}]
[%%expect.type {|
type t = { x : string; }
|}]

type t : any mod contended = { x : int }
type t : any mod portable = { x : int }
type t : any mod many = { x : int }
[%%expect.type {|
type t = { x : int; }
type t = { x : int; }
type t = { x : int; }
|}]

type t : any mod global = { x : int }
[%%expect.error {|
Line 1, characters 0-37:
1 | type t : any mod global = { x : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(* Fields failing on different axes produce one bullet each, each carrying
   only its own violating axes. *)
type t : immutable_data = { mutable a : int; f : int -> int }
[%%expect.error {|
Line 1, characters 0-61:
1 | type t : immutable_data = { mutable a : int; f : int -> int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value non_float
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod external_ = { x : int }
[%%expect.error {|
Line 1, characters 0-40:
1 | type t : any mod external_ = { x : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod external_
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod aliased = { x : int }
[%%expect.error {|
Line 1, characters 0-38:
1 | type t : any mod aliased = { x : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of any mod aliased
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod global = { x : int } [@@unboxed]
type t : any mod portable = { x : int } [@@unboxed]
type t : any mod contended = { x : int } [@@unboxed]
type t : any mod external_ = { x : int } [@@unboxed]
type t : any mod many = { x : int } [@@unboxed]
type t : any mod aliased = { x : int } [@@unboxed]
type t : immediate = { x : int } [@@unboxed]
[%%expect.type {|
type t = { x : int; } [@@unboxed]
type t = { x : int; } [@@unboxed]
type t = { x : int; } [@@unboxed]
type t = { x : int; } [@@unboxed]
type t = { x : int; } [@@unboxed]
type t = { x : int; } [@@unboxed]
type t = { x : int; } [@@unboxed]
|}]

type ('a : immediate) t : any mod global = { x : 'a } [@@unboxed]
type ('a : immediate) t : any mod portable = { x : 'a } [@@unboxed]
type ('a : immediate) t : any mod contended = { x : 'a } [@@unboxed]
type ('a : immediate) t : any mod external_ = { x : 'a } [@@unboxed]
type ('a : immediate) t : any mod many = { x : 'a } [@@unboxed]
type ('a : immediate) t : any mod aliased = { x : 'a } [@@unboxed]
type ('a : immediate) t : immediate = { x : 'a } [@@unboxed]
[%%expect.type {|
type ('a : immediate) t = { x : 'a; } [@@unboxed]
type ('a : immediate) t = { x : 'a; } [@@unboxed]
type ('a : immediate) t = { x : 'a; } [@@unboxed]
type ('a : immediate) t = { x : 'a; } [@@unboxed]
type ('a : immediate) t = { x : 'a; } [@@unboxed]
type ('a : immediate) t = { x : 'a; } [@@unboxed]
type ('a : immediate) t = { x : 'a; } [@@unboxed]
|}]

type u : value
[%%expect.type {|
type u
|}]

type t : any mod global = { x : u } [@@unboxed]
[%%expect.error {|
Line 1, characters 0-47:
1 | type t : any mod global = { x : u } [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with u
         because it's an @@unboxed record type.
       But the kind of type "t" must be a subkind of any mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod portable = { x : u } [@@unboxed]
[%%expect.error {|
Line 1, characters 0-49:
1 | type t : any mod portable = { x : u } [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with u
         because it's an @@unboxed record type.
       But the kind of type "t" must be a subkind of any mod portable
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod contended = { x : u } [@@unboxed]
[%%expect.error {|
Line 1, characters 0-50:
1 | type t : any mod contended = { x : u } [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with u
         because it's an @@unboxed record type.
       But the kind of type "t" must be a subkind of any mod contended
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod external_ = { x : u } [@@unboxed]
[%%expect.error {|
Line 1, characters 0-50:
1 | type t : any mod external_ = { x : u } [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with u
         because it's an @@unboxed record type.
       But the kind of type "t" must be a subkind of any mod external_
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod many = { x : u } [@@unboxed]
[%%expect.error {|
Line 1, characters 0-45:
1 | type t : any mod many = { x : u } [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with u
         because it's an @@unboxed record type.
       But the kind of type "t" must be a subkind of any mod many
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod aliased = { x : u } [@@unboxed]
[%%expect.error {|
Line 1, characters 0-48:
1 | type t : any mod aliased = { x : u } [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with u
         because it's an @@unboxed record type.
       But the kind of type "t" must be a subkind of any mod aliased
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod global = { x : int } [@@unboxed]
let f (x : _ as (_ : immediate)) : (_ as (_ : value mod many)) = x.x
let v : (int as (_ : value mod portable)) = f { x = 5 }
[%%expect.type {|
type t = { x : int; } [@@unboxed]
val f : t -> int
val v : int
|}]

type ('a : immediate) t : value mod many portable = { mutable x : 'a }
[%%expect.type {|
type ('a : immediate) t = { mutable x : 'a; }
|}]

type ('a : immediate) t : value mod global = { mutable x : 'a }
[%%expect.error {|
Line 1, characters 0-63:
1 | type ('a : immediate) t : value mod global = { mutable x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         locality: mod local ≰ mod global
         uniqueness: mod unique ≰ mod aliased
|}]
[%%expect.type {|
|}]

type ('a : immediate) t : value mod aliased = { mutable x : 'a }
[%%expect.error {|
Line 1, characters 0-64:
1 | type ('a : immediate) t : value mod aliased = { mutable x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod aliased
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         uniqueness: mod unique ≰ mod aliased
|}]
[%%expect.type {|
|}]

type ('a : immediate) t : value mod contended = { mutable x : 'a }
[%%expect.error {|
Line 1, characters 0-66:
1 | type ('a : immediate) t : value mod contended = { mutable x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod contended
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         contention: mod uncontended ≰ mod contended
|}]
[%%expect.type {|
|}]

type ('a : immediate) t : value mod external_ = { mutable x : 'a }
[%%expect.error {|
Line 1, characters 0-66:
1 | type ('a : immediate) t : value mod external_ = { mutable x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod external_
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         externality: mod internal ≰ mod external_
|}]
[%%expect.type {|
|}]

type ('a : immediate) t : value mod external64 = { mutable x : 'a }
[%%expect.error {|
Line 1, characters 0-67:
1 | type ('a : immediate) t : value mod external64 = { mutable x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod external64
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         externality: mod internal ≰ mod external64
|}]
[%%expect.type {|
|}]

(*************************************)
(* Test 6: Mode crossing of variants *)

type t : any mod global = Foo | Bar
type t : any mod aliased = Foo | Bar
type t : any mod many = Foo | Bar
type t : any mod portable = Foo | Bar
type t : any mod contended = Foo | Bar
type t : any mod external_ = Foo | Bar
[%%expect.type {|
type t = Foo | Bar
type t = Foo | Bar
type t = Foo | Bar
type t = Foo | Bar
type t = Foo | Bar
type t = Foo | Bar
|}]

type t : any mod contended = Foo of int | Bar
type t : any mod portable = Foo of int | Bar
type t : any mod many = Foo of int | Bar
[%%expect.type {|
type t = Foo of int | Bar
type t = Foo of int | Bar
type t = Foo of int | Bar
|}]

type t : any mod aliased = Foo of int | Bar
[%%expect.error {|
Line 1, characters 0-43:
1 | type t : any mod aliased = Foo of int | Bar
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of any mod aliased
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod global = Foo of int | Bar
[%%expect.error {|
Line 1, characters 0-42:
1 | type t : any mod global = Foo of int | Bar
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of any mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]


type t : any mod external_ = Foo of int | Bar
[%%expect.error {|
Line 1, characters 0-45:
1 | type t : any mod external_ = Foo of int | Bar
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of any mod external_
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod portable = Foo of bool [@@unboxed]
let x = (Foo true : _ as (_ : value mod portable contended aliased))
[%%expect.type {|
type t = Foo of bool [@@unboxed]
val x : t
|}]

type t : value mod global = Foo of int [@@unboxed]
type t : value mod many = Foo of int [@@unboxed]
type t : value mod aliased = Foo of int [@@unboxed]
type t : value mod portable = Foo of int [@@unboxed]
type t : value mod contended = Foo of int [@@unboxed]
type t : value mod external_ = Foo of int [@@unboxed]
[%%expect.type {|
type t = Foo of int [@@unboxed]
type t = Foo of int [@@unboxed]
type t = Foo of int [@@unboxed]
type t = Foo of int [@@unboxed]
type t = Foo of int [@@unboxed]
type t = Foo of int [@@unboxed]
|}]

type t : any mod portable = Foo of t_value [@@unboxed]
[%%expect.error {|
Line 1, characters 0-54:
1 | type t : any mod portable = Foo of t_value [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with t_value
         because it's an @@unboxed variant type.
       But the kind of type "t" must be a subkind of any mod portable
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(***********************************************)
(* Test 7: Inference with modality annotations *)

type 'a t : value mod global portable contended many =
  { x : 'a @@ global portable contended many aliased } [@@unboxed]
[%%expect.type {|
type 'a t = { x : 'a @@ global many portable contended; } [@@unboxed]
|}]

type 'a t : value mod global immutable stateless many non_float =
  Foo of 'a @@ global immutable stateless many aliased [@@unboxed]
[%%expect.error {|
Lines 1-2, characters 0-66:
1 | type 'a t : value mod global immutable stateless many non_float =
2 |   Foo of 'a @@ global immutable stateless many aliased [@@unboxed]
Error: The layout of type "t" is value
         because it's an @@unboxed variant type.
       But the layout of type "t" must be a sublayout of value non_float
         because of the annotation on the declaration of the type t.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]
(* CR layouts v2.8: this could be accepted, if we infer ('a : value mod
   unyielding). We do not currently do this, because we finish inference of the
   type declaration before ever consulting the jkind annotation. Internal
   ticket 5120. *)
(* CR layouts v2.8: In addition, the error message is a little sad, in that it
   reports the jkind of t imprecisely. Really, its jkind should have "mod
   unyielding with 'a @@ stuff" -- because if 'a mode-crossing yielding, then so
   does 'a t (and this is true in practice). What's going on here is that the
   algorithm in typedecl uses the jkind of 'a (which is value) as the jkind of
   'a t (after taking modalities into account). This is misleading, though
   understandable. In the end, though, this bug manifests only as a confusing
   error message, not deeper misbehavior, and so is low priority. When we have
   [layout_of], we'll be able to give a better jkind to [@@unboxed] types, and
   this will likely improve. Internal ticket 5120. *)

type ('a : value mod global) t : value mod global = { x : 'a @@ global } [@@unboxed]
type ('a : immediate) t : immediate = { x : 'a @@ global } [@@unboxed]
type ('a : value mod global) t : value mod global = { x : 'a @@ local } [@@unboxed]
type ('a : value mod global) t : value mod global = Foo of 'a @@ global [@@unboxed]
type ('a : immediate) t : immediate = Foo of 'a @@ global [@@unboxed]
type ('a : value mod global) t : value mod global = Foo of 'a @@ local [@@unboxed]
[%%expect.type {|
type ('a : value mod global) t = { x : 'a @@ global; } [@@unboxed]
type ('a : immediate) t = { x : 'a @@ global; } [@@unboxed]
type ('a : value mod global) t = { x : 'a; } [@@unboxed]
type ('a : value mod global) t = Foo of 'a @@ global [@@unboxed]
type ('a : immediate) t = Foo of 'a @@ global [@@unboxed]
type ('a : value mod global) t = Foo of 'a [@@unboxed]
|}]

type ('a : value mod contended many) t : value mod contended many aliased =
  { x : 'a @@ aliased } [@@unboxed]
[%%expect.type {|
type ('a : value mod many contended) t = { x : 'a @@ aliased; } [@@unboxed]
|}]

type ('a : value mod external_) t : immediate =
  Foo of 'a @@ global portable contended many aliased [@@unboxed]
[%%expect.error {|
Lines 1-2, characters 0-65:
1 | type ('a : value mod external_) t : immediate =
2 |   Foo of 'a @@ global portable contended many aliased [@@unboxed]
Error: The layout of type "t" is value
         because it's an @@unboxed variant type.
       But the layout of type "t" must be a sublayout of value non_pointer
         because of the annotation on the declaration of the type t.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]
(* CR layouts v2.8: this should be accepted. Internal ticket 5120. *)

type 'a t : value mod many = { x : 'a @@ many }
type 'a t : value mod contended = { x : 'a @@ contended }
type 'a t : value mod portable = { x : 'a @@ portable }
[%%expect.type {|
type 'a t = { x : 'a @@ many; }
type 'a t = { x : 'a @@ contended; }
type 'a t = { x : 'a @@ portable; }
|}]

type 'a t : immutable_data with 'a @@ many = { x : 'a @@ many }
type 'a t : immutable_data with 'a @@ contended = { x : 'a @@ contended }
type 'a t : immutable_data with 'a @@ portable = { x : 'a @@ portable }
[%%expect.type {|
type 'a t = { x : 'a @@ many; }
type 'a t = { x : 'a @@ contended; }
type 'a t = { x : 'a @@ portable; }
|}]

type 'a t : value mod aliased = { x : 'a @@ aliased }
[%%expect.error {|
Line 1, characters 0-53:
1 | type 'a t : value mod aliased = { x : 'a @@ aliased }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod aliased
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type 'a t : value mod global = { x : 'a @@ global }
[%%expect.error {|
Line 1, characters 0-51:
1 | type 'a t : value mod global = { x : 'a @@ global }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a @@ forkable unyielding
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         locality: mod local ≰ mod global
         uniqueness: mod unique ≰ mod aliased
|}]
[%%expect.type {|
|}]

(*****************************)
(* Test 8: Kind intersection *)

type ('a : value mod aliased) t = ('a : value mod global)
type ('a : immediate) t = ('a : value)
type ('a : value) t = ('a : immediate)
type ('a : value mod external_ stateless many unyielding non_float) t = ('a : value mod immutable global)
type ('a : value) t = ('a : any)
type ('a : value) t = ('a : value)
type ('a : bits32 mod aliased) t = ('a : any mod global)
[%%expect.type {|
type ('a : value mod global) t = 'a
type ('a : immediate) t = 'a
type ('a : immediate) t = 'a
type ('a : (value mod everything) non_float) t = 'a
type 'a t = 'a
type 'a t = 'a
type ('a : bits32 mod global) t = 'a
|}]

type ('a : bits32) t = ('a : word)
[%%expect.error {|
Line 1, characters 29-33:
1 | type ('a : bits32) t = ('a : word)
                                 ^^^^
Error: Bad layout annotation:
         The layout of "'a" is bits32
           because of the annotation on 'a in the declaration of the type t.
         But the layout of "'a" must overlap with word
           because of the annotation on the type variable 'a.
|}]
[%%expect.type {|
|}]

let f : ('a : any mod global) -> ('a: any mod contended) = fun x -> x
let f : ('a : value mod external64) -> ('a: any mod external_) = fun x -> x
let f : ('a : value) -> ('a: immediate) = fun x -> x
[%%expect.type {|
val f : 'a -> 'a
val f : ('a : value mod external_). 'a -> 'a
val f : ('a : immediate). 'a -> 'a
|}]

let f : ('a : value) -> ('a: float32) = fun x -> x
[%%expect.error {|
Line 1, characters 29-36:
1 | let f : ('a : value) -> ('a: float32) = fun x -> x
                                 ^^^^^^^
Error: Bad layout annotation:
         The layout of "'a" is value
           because of the annotation on the type variable 'a.
         But the layout of "'a" must overlap with float32
           because of the annotation on the type variable 'a.
|}]
[%%expect.type {|
|}]

val x : 'a. ('a : value mod global)
[%%expect.error {|
Line 1, characters 8-35:
1 | val x : 'a. ('a : value mod global)
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was defaulted to have kind value.
       But it was inferred to have kind value mod global
         because of the annotation on the type variable 'a.
|}]
[%%expect.type {|
|}]

(*****************)
(* Test 9: GADTs *)

type _ t =
  | K : (_ : value mod global) t

let f (type a : value) (x : a t) =
  let y : a @ local = assert false in
  match x with
  | K -> y

[%%expect.type {|
type _ t = K : ('a : value mod global). 'a t
val f : 'a t -> 'a
|}]

type _ t'' =
  | A : ('a : immediate) t''
  | B : ('b : value mod portable) -> ('b : value mod aliased) t''
  | C : _ t''

let f (type a : value) (x : a t'') =
  let y : a = assert false in
  match x with
  | A ->
    let f (_ : _ as (_ : immediate)) = () in
    f y
  | B z ->
    let f : ('a : value mod portable aliased). 'a -> 'a -> _ = fun _ _ -> () in
    f y z
  | C ->
    ()

[%%expect.type {|
type _ t'' =
    A : ('a : immediate). 'a t''
  | B : ('b : value mod aliased portable). 'b -> 'b t''
  | C : 'c t''
val f : 'a t'' -> unit
|}]

type _ t =
  | A : ('a : immediate) t
  | B : ('b : value mod portable) -> ('b : value mod aliased) t
  | C : _ t

let f (type a : value) (x : a t) =
  let y : a = assert false in
  match x with
  | A ->
    let f (_ : _ as (_ : immediate)) = () in
    f y
  | B z ->
    let f : ('a : value mod portable aliased). 'a -> 'a -> _ = fun _ _ -> () in
    f y z
  | C ->
    let f (_ : _ as (_ : immediate)) = () in
    f y

[%%expect.error {|
Line 17, characters 6-7:
17 |     f y
           ^
Error: The value "y" has type "a" but an expression was expected of type
         "('a : immediate)"
       The layout of a is value
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be a sublayout of value non_pointer
         because of the definition of f at line 16, characters 10-41.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
type _ t =
    A : ('a : immediate). 'a t
  | B : ('b : value mod aliased portable). 'b -> 'b t
  | C : 'c t
|}]

(********************)
(* Test 10: Objects *)

type t : value = < >
[%%expect.type {|
type t = <  >
|}]

type t : value mod global = < >
[%%expect.type {|
type t = <  >
|}]

let x : (_ as (_ : value)) = object end
[%%expect.type {|
val x : <  >
|}]

let x : (_ as (_ : value mod global)) = object end
[%%expect.type {|
val x : <  >
|}]

let x : (_ as (_ : value mod many)) = object end
[%%expect.type {|
val x : <  >
|}]

let x : (_ as (_ : value mod aliased)) = object end
[%%expect.type {|
val x : <  >
|}]

let x : (_ as (_ : value mod portable)) = object end
[%%expect.error {|
Line 1, characters 42-52:
1 | let x : (_ as (_ : value mod portable)) = object end
                                              ^^^^^^^^^^
Error: This expression has type "<  >" but an expression was expected of type
         "('a : value mod portable)"
       The kind of <  > is value non_float mod global many
         because it's the type of an object.
       But the kind of <  > must be a subkind of value mod portable
         because of the annotation on the wildcard _ at line 1, characters 19-37.
|}]
[%%expect.type {|
|}]

let x : (_ as (_ : value mod contended)) = object end
[%%expect.error {|
Line 1, characters 43-53:
1 | let x : (_ as (_ : value mod contended)) = object end
                                               ^^^^^^^^^^
Error: This expression has type "<  >" but an expression was expected of type
         "('a : value mod contended)"
       The kind of <  > is value non_float mod global many
         because it's the type of an object.
       But the kind of <  > must be a subkind of value mod contended
         because of the annotation on the wildcard _ at line 1, characters 19-38.
|}]
[%%expect.type {|
|}]

let x : (_ as (_ : value mod external_)) = object end
[%%expect.error {|
Line 1, characters 43-53:
1 | let x : (_ as (_ : value mod external_)) = object end
                                               ^^^^^^^^^^
Error: This expression has type "<  >" but an expression was expected of type
         "('a : value mod external_)"
       The kind of <  > is value non_float mod global many
         because it's the type of an object.
       But the kind of <  > must be a subkind of value mod external_
         because of the annotation on the wildcard _ at line 1, characters 19-38.
|}]
[%%expect.type {|
|}]

(****************************************)
(* Test 11: Inference of type parameter *)

type 'a t : any = 'a
[%%expect.type {|
type 'a t = 'a
|}]

type 'a t : value = 'a
[%%expect.type {|
type 'a t = 'a
|}]

type 'a t : value mod global = 'a
[%%expect.type {|
type ('a : value mod global) t = 'a
|}]

type 'a t : word = 'a
[%%expect.error {|
Line 1, characters 0-21:
1 | type 'a t : word = 'a
    ^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "'a" is value
         because of the definition of t at line 1, characters 0-21.
       But the layout of type "'a" must overlap with word
         because of the definition of t at line 1, characters 0-21.
|}]
[%%expect.type {|
|}]
(* CR layouts v2.8: this should be accepted; 'a should be inferred to have kind
   word. Internal ticket 5120. *)

type 'a t : any = private 'a
[%%expect.type {|
type 'a t = private 'a
|}]

type 'a t : value = private 'a
[%%expect.type {|
type 'a t = private 'a
|}]

type 'a t : value mod global = private 'a
[%%expect.type {|
type ('a : value mod global) t = private 'a
|}]

(* Refining a parameter from the manifest must not skip checking its uses. *)
type 'a t : value mod global = 'a
and u = (int -> int) t
[%%expect.error {|
Line 2, characters 8-22:
2 | and u = (int -> int) t
            ^^^^^^^^^^^^^^
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The kind of int -> int is value non_float mod aliased immutable
           because it's a function type.
         But the kind of int -> int must be a subkind of value mod global
           because of the definition of t at line 1, characters 0-33.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
[%%expect.type {|
|}]

type 'a t : value mod global = 'a u
and 'a u = 'a
[%%expect.type {|
type ('a : value mod global) t = 'a u
and 'a u = 'a
|}]

type 'a t : word = private 'a
[%%expect.error {|
Line 1, characters 0-29:
1 | type 'a t : word = private 'a
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "'a" is value
         because of the definition of t at line 1, characters 0-29.
       But the layout of type "'a" must overlap with word
         because of the definition of t at line 1, characters 0-29.
|}]
[%%expect.type {|
|}]
(* CR layouts v2.8: this should be accepted; 'a should be inferred to have kind
  word. Internal ticket 5120. *)

type 'a t : value mod global = Foo of 'a [@@unboxed]
[%%expect.error {|
Line 1, characters 0-52:
1 | type 'a t : value mod global = Foo of 'a [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value mod everything mod dynamic with 'a
         because it's an @@unboxed variant type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]
(* CR layouts v2.8: this should be accepted; 'a should be inferred to have kind
  value mod global. Internal ticket 5120. *)

type 'a t : value mod global = { x : 'a }
[%%expect.error {|
Line 1, characters 0-41:
1 | type 'a t : value mod global = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type 'a t : value mod many = { x : 'a }
[%%expect.error {|
Line 1, characters 0-39:
1 | type 'a t : value mod many = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod many
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(*************************************)
(* Test 12: Bug in check_constraints *)

(* This requires the [Ctype.instance] call in [check_constraints_rec]. *)
type 'a u
type 'a t =
  | None
  | Some of ('a * 'a) t u

[%%expect.type {|
type 'a u
type 'a t = None | Some of ('a * 'a) t u
|}]

(*********************************)
(* Test 13: Bug in class methods *)

type t_3 =
  | Atom of string
  | List of t_3 list

class type sexp_of =
    object
      method array : ('a -> t_3) -> ('a array -> t_3)
    end


[%%expect.type {|
type t_3 = Atom of string | List of t_3 list
class type sexp_of = object method array : ('a -> t_3) -> 'a array -> t_3 end
|}]

(*******************************)
(* Test 14: Bug in rec modules *)
module rec Gadt_option : sig
  type 'a t = T : 'a option -> 'a t [@@unboxed]
end = Gadt_option

and Also_gadt_option : sig
  type 'a t = 'a Gadt_option.t
end = struct
  type 'a t = 'a Gadt_option.t
end
[%%expect.type {|
module rec Gadt_option :
  sig type 'a t = T : 'a option -> 'a t [@@unboxed] end
and Also_gadt_option : sig type 'a t = 'a Gadt_option.t end
|}]

(*********************************)
(* Test 15: principality *)

let id x = x
let require_portable (_ : ('a : value mod portable)) = ()
type 'a t = Box of 'a

let f x =
  match true with
  | true ->
    let _ : int = x in
    ()
  | false ->
    (Box x)
     |> id
     |> require_portable
[%%expect.error {|
Line 11, characters 4-11:
11 |     (Box x)
         ^^^^^^^
Error: This constructor has type "'a t" but an expression was expected of type
         "('b : value mod portable)"
       The kind of 'a t is immutable_data with 'a
         because of the definition of t at line 3, characters 0-21.
       But the kind of 'a t must be a subkind of value mod portable
         because of the definition of require_portable at line 2, characters 21-57.
|}]
[%%expect.type {|
val id : 'a -> 'a
val require_portable : ('a : value mod portable). 'a -> unit
type 'a t = Box of 'a
|}]

(*********************************)
(* Test 16: principality *)

let id x = x
let require_portable (_ : ('a : value mod portable)) = ()
type 'a t = Box of 'a

let f x =
  match true with
  | true ->
    let _ : int = x in
    ()
  | false ->
    (Box x)
     |> id
     |> require_portable
[%%expect.error {|
Line 11, characters 4-11:
11 |     (Box x)
         ^^^^^^^
Error: This constructor has type "'a t" but an expression was expected of type
         "('b : value mod portable)"
       The kind of 'a t is immutable_data with 'a
         because of the definition of t at line 3, characters 0-21.
       But the kind of 'a t must be a subkind of value mod portable
         because of the definition of require_portable at line 2, characters 21-57.
|}]
[%%expect.type {|
val id : 'a -> 'a
val require_portable : ('a : value mod portable). 'a -> unit
type 'a t = Box of 'a
|}]

(*********************************)
(* Test 17: extensible variants *)

(* The best kind an extensible variant can get is [value mod non_float] *)
type extensible : value mod non_float = ..
[%%expect.type {|
type extensible = ..
|}]

(* Since the kind is [best], it should normalize away *)
module M : sig
  type t : value non_float mod everything with extensible
end = struct
  type t : value mod non_float
end
[%%expect.type {|
module M : sig type t : value non_float end
|}]

(**************************)
(* Test 18: identity type *)

(* This tests a bug seen in practice *)
module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t = 'a
end

[%%expect.type {|
module M : sig type 'a t : value mod portable with 'a end
|}]

module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t = { x : 'a } [@@unboxed]
end

[%%expect.type {|
module M : sig type 'a t : value mod portable with 'a end
|}]

module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t = Mk of { x : 'a } [@@unboxed]
end

[%%expect.type {|
module M : sig type 'a t : value mod portable with 'a end
|}]

module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t = Mk of 'a [@@unboxed]
end

[%%expect.type {|
module M : sig type 'a t : value mod portable with 'a end
|}]

module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t = #{ x : 'a }
end

[%%expect.type {|
module M : sig type 'a t : value mod portable with 'a end
|}]

module M : sig
  type 'a t : value mod portable
end = struct
  type 'a t = { x : 'a @@ portable } [@@unboxed]
end

[%%expect.type {|
module M : sig type 'a t : value mod portable end
|}]

module M : sig
  type 'a t : value mod portable contended with 'a @@ portable
end = struct
  type 'a t = { x : 'a @@ portable } [@@unboxed]
end

[%%expect.type {|
module M :
  sig type 'a t : value mod portable contended with 'a @@ portable end
|}]

(***********************************************)
(* Test 19: identity type in a with-constraint *)

(* This tests a bug seen in practice *)
module type S = sig
  type 'a t : value mod portable with 'a
end

module type S2 = S with type 'a t = 'a

[%%expect.type {|
module type S = sig type 'a t : value mod portable with 'a end
module type S2 = sig type 'a t = 'a end
|}]

(***************************************************)
(* Test 20: printing of [mod everything separable] *)

module M : sig
  type 'a t : value_or_null mod everything separable
end = struct
  type 'a t : value_or_null mod everything
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type 'a t : value_or_null mod everything
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : value_or_null mod everything end
       is not included in
         sig type 'a t : (value_or_null mod everything) separable end
       Type declarations do not match:
         type 'a t : value_or_null mod everything
       is not included in
         type 'a t : (value_or_null mod everything) separable
       The layout of the first is value_or_null
         because of the definition of t at line 4, characters 2-42.
       But the layout of the first must be a sublayout of value_maybe_null
         because of the definition of t at line 2, characters 2-52.
|}]
[%%expect.type {|
|}]

(****************************************************)
(* Test 21: modalities are properly handled by fuel *)

type t : value mod contended
type a = t
type b = Foo of a
type c : value mod portable contended = { a : a @@ portable; b : b }
[%%expect.error {|
Line 4, characters 0-68:
4 | type c : value mod portable contended = { a : a @@ portable; b : b }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with a
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = t
type b = Foo of a
|}]

type t : value mod contended
type a = t
type b = { a : a }
type c : value mod portable contended = A of a @@ portable | B of b
[%%expect.error {|
Line 4, characters 0-67:
4 | type c : value mod portable contended = A of a @@ portable | B of b
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with a/2
         because it's a boxed variant type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = t
type b = { a : a; }
|}]

type t : value mod contended
type a = t
type b0 = { a : a }
type b = { b0 : b0 } [@@unboxed]
type c : value mod portable contended = A of a @@ portable | B of b
[%%expect.error {|
Line 5, characters 0-67:
5 | type c : value mod portable contended = A of a @@ portable | B of b
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with a/3
         because it's a boxed variant type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = t
type b0 = { a : a; }
type b = { b0 : b0; } [@@unboxed]
|}]

type t : value mod contended
type a = t
type b = Foo of a
type c : value mod portable contended = { b : b; a : a @@ portable }
[%%expect.error {|
Line 4, characters 0-68:
4 | type c : value mod portable contended = { b : b; a : a @@ portable }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with a/4
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = t
type b = Foo of a
|}]

type t : value mod contended
type b = Foo of a
and a = t
type c : value mod portable contended = { a : a @@ portable; b : b }
[%%expect.error {|
Line 4, characters 0-68:
4 | type c : value mod portable contended = { a : a @@ portable; b : b }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with a/5
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type b = Foo of a
and a = t
|}]

type 'a t : value mod contended
type 'a a = 'a t
type 'a b = Foo of 'a a
type 'a c : value mod portable contended = { a : 'a a @@ portable; b : 'a b }
[%%expect.error {|
Line 4, characters 0-77:
4 | type 'a c : value mod portable contended = { a : 'a a @@ portable; b : 'a b }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with 'a a/6
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type 'a t : value mod contended
type 'a a = 'a t
type 'a b = Foo of 'a a
|}]

type 'a t : value mod contended portable with 'a
type 'a a = 'a t
type 'a b = Foo of 'a a
type ('a : value mod contended portable, 'b : value mod contended) c
  : value mod contended portable =
  { b : 'b a @@ portable
  ; a : 'a a
  ; c : 'b b
  }
[%%expect.error {|
Lines 4-9, characters 0-3:
4 | type ('a : value mod contended portable, 'b : value mod contended) c
5 |   : value mod contended portable =
6 |   { b : 'b a @@ portable
7 |   ; a : 'a a
8 |   ; c : 'b b
9 |   }
Error: The kind of type "c" is immutable_data with 'a a/7 with 'b a/7
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type 'a t : value mod portable contended with 'a
type 'a a = 'a t
type 'a b = Foo of 'a a
|}]

type 'a r : immutable_data with 'a @@ portable
type 'a t : immutable_data with 'a r = { x : 'a }
[%%expect.error {|
Line 2, characters 0-49:
2 | type 'a t : immutable_data with 'a r = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data with 'a r
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
type 'a r : immutable_data with 'a @@ portable
|}]

type 'a r : immutable_data with 'a @@ portable
type 'a t : immutable_data with 'a r = { x : 'a @@ portable }
[%%expect.error {|
Line 2, characters 0-61:
2 | type 'a t : immutable_data with 'a r = { x : 'a @@ portable }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a @@ portable
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data with 'a r/2
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         linearity: mod many with 'a ≰ mod many with 'a r/2
         contention: mod contended with 'a ≰ mod contended with 'a r/2
         forkable: mod forkable with 'a ≰ mod forkable with 'a r/2
         yielding: mod unyielding with 'a ≰ mod unyielding with 'a r/2
         statefulness: mod stateless with 'a ≰ mod stateless with 'a r/2
         visibility: mod immutable with 'a ≰ mod immutable with 'a r/2
|}]
[%%expect.type {|
type 'a r : immutable_data with 'a @@ portable
|}]

type 'a portable = { portable : 'a @@ portable }
type 'a contended = { contended : 'a @@ contended }
type t : value
type q = t
type r : value mod portable contended =
  | Foo of int * (t * (bool -> string)) portable
  | Bar of string * (int ref * q) contended
[%%expect.error {|
Lines 5-7, characters 0-43:
5 | type r : value mod portable contended =
6 |   | Foo of int * (t * (bool -> string)) portable
7 |   | Bar of string * (int ref * q) contended
Error: The kind of type "r" is
           value non_float
             mod portable contended
             with q @@ contended
             with t @@ portable
         because it's a boxed variant type.
       But the kind of type "r" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type r.

       The first mode-crosses less than the second along:
         contention: mod contended with t ≰ mod contended
         portability: mod portable with q ≰ mod portable
|}]
[%%expect.type {|
type 'a portable = { portable : 'a @@ portable; }
type 'a contended = { contended : 'a @@ contended; }
type t
type q = t
|}]

type 'a portable = { portable : 'a @@ portable }
type 'a contended = { contended : 'a @@ contended }
type t : value
type q = t
type r : value mod portable shared =
  | Foo of int * (t * (bool -> string)) portable
  | Bar of string * (int ref * q) contended
[%%expect.error {|
Lines 5-7, characters 0-43:
5 | type r : value mod portable shared =
6 |   | Foo of int * (t * (bool -> string)) portable
7 |   | Bar of string * (int ref * q) contended
Error: The kind of type "r" is
           value non_float
             mod portable contended
             with q/2 @@ contended
             with t/2 @@ portable
         because it's a boxed variant type.
       But the kind of type "r" must be a subkind of value mod portable shared
         because of the annotation on the declaration of the type r.

       The first mode-crosses less than the second along:
         contention: mod contended with t/2 ≰ mod shared
         portability: mod portable with q/2 ≰ mod portable
|}]
[%%expect.type {|
type 'a portable = { portable : 'a @@ portable; }
type 'a contended = { contended : 'a @@ contended; }
type t
type q = t
|}]

type t : value mod contended
type a = [`Bar of t]
type b = Foo of a
type c : value mod portable contended = { a : a @@ portable; b : b }
[%%expect.error {|
Line 4, characters 0-68:
4 | type c : value mod portable contended = { a : a @@ portable; b : b }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with t/3
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = [ `Bar of t ]
type b = Foo of a
|}]

type t : value mod contended
type a = Bar : t -> a
type b = Foo of a
type c : value mod portable contended = { a : a @@ portable; b : b }
[%%expect.error {|
Line 4, characters 0-68:
4 | type c : value mod portable contended = { a : a @@ portable; b : b }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with t/4
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = Bar : t -> a
type b = Foo of a
|}]

type t : value mod contended
type a = t
type b = Foo of a

type u : value mod contended
type c = u
type d = Bar of c

type e : value mod portable contended =
  { a : a @@ portable; b : b; c : c @@ portable; d : d }
[%%expect.error {|
Lines 9-10, characters 0-56:
 9 | type e : value mod portable contended =
10 |   { a : a @@ portable; b : b; c : c @@ portable; d : d }
Error: The kind of type "e" is immutable_data with a/8 with c
         because it's a boxed record type.
       But the kind of type "e" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type e.
|}]
[%%expect.type {|
type t : value mod contended
type a = t
type b = Foo of a
type u : value mod contended
type c = u
type d = Bar of c
|}]

type t : value mod contended
type a = t
type b = Foo of a
type c : value mod portable contended = { a : a * int @@ portable; b : b }
[%%expect.error {|
Line 4, characters 0-74:
4 | type c : value mod portable contended = { a : a * int @@ portable; b : b }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with a/9
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = t
type b = Foo of a
|}]

type t : value mod contended
type a = t
type b = Foo of a
type c : value mod portable contended = { a : a @@ portable; b : b * int }
[%%expect.error {|
Line 4, characters 0-74:
4 | type c : value mod portable contended = { a : a @@ portable; b : b * int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "c" is immutable_data with a/10
         because it's a boxed record type.
       But the kind of type "c" must be a subkind of
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
[%%expect.type {|
type t : value mod contended
type a = t
type b = Foo of a
|}]
