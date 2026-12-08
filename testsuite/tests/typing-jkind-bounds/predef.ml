(* TEST
   flags = "-no-ikinds";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

let use_global : 'a @ global -> unit = fun _ -> ()
let use_unique : 'a @ unique -> unit = fun _ -> ()
let use_uncontended : 'a @ uncontended -> unit = fun _ -> ()
let use_portable : 'a @ portable -> unit = fun _ -> ()
let use_many : 'a @ many -> unit = fun _ -> ()

type ('a : value mod global) require_global
type ('a : value mod aliased) require_aliased
type ('a : value mod contended) require_contended
type ('a : value mod portable) require_portable
type ('a : value mod many) require_many
type ('a : value mod non_null) require_nonnull
type ('a : value mod external_) require_external
[%%expect.type {|
val use_global : 'a -> unit
val use_unique : 'a @ unique -> unit
val use_uncontended : 'a -> unit
val use_portable : 'a @ portable -> unit
val use_many : 'a -> unit
type ('a : value mod global) require_global
type ('a : value mod aliased) require_aliased
type ('a : value mod contended) require_contended
type ('a : value mod portable) require_portable
type ('a : value mod many) require_many
type 'a require_nonnull
type ('a : value mod external_) require_external
|}]

(* option *)
type t : immutable_data = int option
type t : mutable_data = int ref option
type 'a t : immutable_data with 'a = 'a option
type ('a : immutable_data) t : immutable_data = 'a option
[%%expect.type {|
type t = int option
type t = int ref option
type 'a t = 'a option
type ('a : immutable_data) t = 'a option
|}]

type 'a t : immutable_data = 'a option
[%%expect.error {|
Line 1, characters 0-38:
1 | type 'a t : immutable_data = 'a option
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a option" is immutable_data with 'a
         because it's a boxed variant type.
       But the kind of type "'a option" must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-38.
|}]

type t : immutable_data = int ref option
[%%expect.error {|
Line 1, characters 0-40:
1 | type t : immutable_data = int ref option
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "int ref option" is mutable_data
         because it's a boxed variant type.
       But the kind of type "int ref option" must be a subkind of
           immutable_data
         because of the definition of t at line 1, characters 0-40.
|}]

type t_test = int option require_portable
type t_test = int option require_many
type t_test = int option require_contended
type ('a : value mod portable) t_test = 'a option require_portable
(* CR layouts v2.8: fix in principal case. Internal ticket 5111 *)
[%%expect.principal {|
Line 1, characters 14-24:
1 | type t_test = int option require_portable
                  ^^^^^^^^^^
Error: This type "int option" should be an instance of type
         "('a : value mod portable)"
       The kind of int option is immutable_data with int
         because it's a boxed variant type.
       But the kind of int option must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.

Line 2, characters 14-24:
2 | type t_test = int option require_many
                  ^^^^^^^^^^
Error: This type "int option" should be an instance of type
         "('a : value mod many)"
       The kind of int option is immutable_data with int
         because it's a boxed variant type.
       But the kind of int option must be a subkind of value mod many
         because of the definition of require_many at line 13, characters 0-39.

Line 3, characters 14-24:
3 | type t_test = int option require_contended
                  ^^^^^^^^^^
Error: This type "int option" should be an instance of type
         "('a : value mod contended)"
       The kind of int option is immutable_data with int
         because it's a boxed variant type.
       But the kind of int option must be a subkind of value mod contended
         because of the definition of require_contended at line 11, characters 0-49.

Line 4, characters 40-49:
4 | type ('a : value mod portable) t_test = 'a option require_portable
                                            ^^^^^^^^^
Error: This type "'a option" should be an instance of type
         "('b : value mod portable)"
       The kind of 'a option is immutable_data with 'a
         because it's a boxed variant type.
       But the kind of 'a option must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]
[%%expect.type {|
type t_test = int option require_portable
type t_test = int option require_many
type t_test = int option require_contended
type ('a : value mod portable) t_test = 'a option require_portable
|}]

type t_test = (unit -> unit) option require_portable
[%%expect.error {|
Line 1, characters 14-35:
1 | type t_test = (unit -> unit) option require_portable
                  ^^^^^^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) option" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) option is value non_float mod immutable
         because it's a boxed variant type.
       But the kind of (unit -> unit) option must be a subkind of
           value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]
[%%expect.principal {|
Line 1, characters 14-35:
1 | type t_test = (unit -> unit) option require_portable
                  ^^^^^^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) option" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) option is immutable_data with unit -> unit
         because it's a boxed variant type.
       But the kind of (unit -> unit) option must be a subkind of
           value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]

type t_test = int option require_global
[%%expect.error {|
Line 1, characters 14-24:
1 | type t_test = int option require_global
                  ^^^^^^^^^^
Error: This type "int option" should be an instance of type
         "('a : value mod global)"
       The kind of int option is immutable_data
         because it's a boxed variant type.
       But the kind of int option must be a subkind of value mod global
         because of the definition of require_global at line 9, characters 0-43.
|}]
[%%expect.principal {|
Line 1, characters 14-24:
1 | type t_test = int option require_global
                  ^^^^^^^^^^
Error: This type "int option" should be an instance of type
         "('a : value mod global)"
       The kind of int option is immutable_data with int
         because it's a boxed variant type.
       But the kind of int option must be a subkind of value mod global
         because of the definition of require_global at line 9, characters 0-43.
|}]

let foo (t : int option @ contended portable once) =
  use_many t;
  use_uncontended t;
  use_portable t
[%%expect.type {|
val foo : int option @ once portable contended -> unit
|}]

let foo (t : int option @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 46-47:
1 | let foo (t : int option @ local) = use_global t [@nontail]
                                                  ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(* ref *)
type t : mutable_data = int ref
type 'a t : mutable_data with 'a = 'a ref
type ('a : mutable_data) t : mutable_data = 'a list
[%%expect.type {|
type t = int ref
type 'a t = 'a ref
type ('a : mutable_data) t = 'a list
|}]

type t : immutable_data = int ref
[%%expect.error {|
Line 1, characters 0-33:
1 | type t : immutable_data = int ref
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "int ref" is mutable_data.
       But the kind of type "int ref" must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-33.
|}]

type 'a t : mutable_data = 'a ref
[%%expect.error {|
Line 1, characters 0-33:
1 | type 'a t : mutable_data = 'a ref
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a ref" is
           mutable_data with 'a @@ forkable unyielding many.
       But the kind of type "'a ref" must be a subkind of mutable_data
         because of the definition of t at line 1, characters 0-33.

       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
         statefulness: mod stateless with 'a ≰ mod stateless
|}]

type t_test = int ref require_portable
type t_test = int ref require_many
type ('a : value mod portable) t_test = 'a ref require_portable
(* CR layouts v2.8: fix in principal case. Internal ticket 5111 *)
[%%expect.principal {|
Line 1, characters 14-21:
1 | type t_test = int ref require_portable
                  ^^^^^^^
Error: This type "int ref" should be an instance of type
         "('a : value mod portable)"
       The kind of int ref is
           mutable_data with int @@ forkable unyielding many.
       But the kind of int ref must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.

       The first mode-crosses less than the second along:
         portability: mod portable with int ≰ mod portable

type t_test = int ref require_many

Line 3, characters 40-46:
3 | type ('a : value mod portable) t_test = 'a ref require_portable
                                            ^^^^^^
Error: This type "'a ref" should be an instance of type
         "('b : value mod portable)"
       The kind of 'a ref is mutable_data with 'a @@ forkable unyielding many.
       But the kind of 'a ref must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.

       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
|}]
[%%expect.type {|
type t_test = int ref require_portable
type t_test = int ref require_many
type ('a : value mod portable) t_test = 'a ref require_portable
|}]

type t_test = int ref require_contended
[%%expect.error {|
Line 1, characters 14-21:
1 | type t_test = int ref require_contended
                  ^^^^^^^
Error: This type "int ref" should be an instance of type
         "('a : value mod contended)"
       The kind of int ref is mutable_data.
       But the kind of int ref must be a subkind of value mod contended
         because of the definition of require_contended at line 11, characters 0-49.
|}]
[%%expect.principal {|
Line 1, characters 14-21:
1 | type t_test = int ref require_contended
                  ^^^^^^^
Error: This type "int ref" should be an instance of type
         "('a : value mod contended)"
       The kind of int ref is
           mutable_data with int @@ forkable unyielding many.
       But the kind of int ref must be a subkind of value mod contended
         because of the definition of require_contended at line 11, characters 0-49.

       The first mode-crosses less than the second along:
         contention: mod uncontended ≰ mod contended
|}]

let foo (t : int ref @ portable once) =
  use_many t;
  use_portable t
[%%expect.type {|
val foo : int ref @ once portable -> unit
|}]

let foo (t : int ref @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 52-53:
1 | let foo (t : int ref @ contended) = use_uncontended t
                                                        ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

(* list *)
type t : immutable_data = int list
type t : mutable_data = int ref list
type ('a : immutable_data) t : immutable_data = 'a list
[%%expect.type {|
type t = int list
type t = int ref list
type ('a : immutable_data) t = 'a list
|}]

type 'a t : immutable_data with 'a = 'a list
[%%expect.type {|
type 'a t = 'a list
|}]

type 'a t : immutable_data = 'a list
[%%expect.error {|
Line 1, characters 0-36:
1 | type 'a t : immutable_data = 'a list
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a list" is immutable_data with 'a
         because it's a boxed variant type.
       But the kind of type "'a list" must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-36.
|}]

type t : immutable_data = int ref list
[%%expect.error {|
Line 1, characters 0-38:
1 | type t : immutable_data = int ref list
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "int ref list" is mutable_data
         because it's a boxed variant type.
       But the kind of type "int ref list" must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-38.
|}]

type t_test = int list require_portable
type t_test = int list require_many
type t_test = int list require_contended
type ('a : value mod portable) t_test = 'a list require_portable
(* CR layouts v2.8: fix in principal case. Internal ticket 5111 *)
[%%expect.principal {|
Line 1, characters 14-22:
1 | type t_test = int list require_portable
                  ^^^^^^^^
Error: This type "int list" should be an instance of type
         "('a : value mod portable)"
       The kind of int list is immutable_data with int
         because it's a boxed variant type.
       But the kind of int list must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.

Line 2, characters 14-22:
2 | type t_test = int list require_many
                  ^^^^^^^^
Error: This type "int list" should be an instance of type "('a : value mod many)"
       The kind of int list is immutable_data with int
         because it's a boxed variant type.
       But the kind of int list must be a subkind of value mod many
         because of the definition of require_many at line 13, characters 0-39.

Line 3, characters 14-22:
3 | type t_test = int list require_contended
                  ^^^^^^^^
Error: This type "int list" should be an instance of type
         "('a : value mod contended)"
       The kind of int list is immutable_data with int
         because it's a boxed variant type.
       But the kind of int list must be a subkind of value mod contended
         because of the definition of require_contended at line 11, characters 0-49.

Line 4, characters 40-47:
4 | type ('a : value mod portable) t_test = 'a list require_portable
                                            ^^^^^^^
Error: This type "'a list" should be an instance of type
         "('b : value mod portable)"
       The kind of 'a list is immutable_data with 'a
         because it's a boxed variant type.
       But the kind of 'a list must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]
[%%expect.type {|
type t_test = int list require_portable
type t_test = int list require_many
type t_test = int list require_contended
type ('a : value mod portable) t_test = 'a list require_portable
|}]

type t_test = (unit -> unit) list require_portable
[%%expect.error {|
Line 1, characters 14-33:
1 | type t_test = (unit -> unit) list require_portable
                  ^^^^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) list" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) list is value non_float mod immutable
         because it's a boxed variant type.
       But the kind of (unit -> unit) list must be a subkind of
           value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]
[%%expect.principal {|
Line 1, characters 14-33:
1 | type t_test = (unit -> unit) list require_portable
                  ^^^^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) list" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) list is immutable_data with unit -> unit
         because it's a boxed variant type.
       But the kind of (unit -> unit) list must be a subkind of
           value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]

type t_test = int list require_global
[%%expect.error {|
Line 1, characters 14-22:
1 | type t_test = int list require_global
                  ^^^^^^^^
Error: This type "int list" should be an instance of type
         "('a : value mod global)"
       The kind of int list is immutable_data
         because it's a boxed variant type.
       But the kind of int list must be a subkind of value mod global
         because of the definition of require_global at line 9, characters 0-43.
|}]
[%%expect.principal {|
Line 1, characters 14-22:
1 | type t_test = int list require_global
                  ^^^^^^^^
Error: This type "int list" should be an instance of type
         "('a : value mod global)"
       The kind of int list is immutable_data with int
         because it's a boxed variant type.
       But the kind of int list must be a subkind of value mod global
         because of the definition of require_global at line 9, characters 0-43.
|}]

let foo (t : int list @ contended portable once) =
  use_many t;
  use_uncontended t;
  use_portable t
[%%expect.type {|
val foo : int list @ once portable contended -> unit
|}]

let foo (t : int list @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 44-45:
1 | let foo (t : int list @ local) = use_global t [@nontail]
                                                ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(* array *)
type t : mutable_data = int array
type 'a t : mutable_data with 'a = 'a array
type ('a : mutable_data) t : mutable_data = 'a array
[%%expect.type {|
type t = int array
type 'a t = 'a array
type ('a : mutable_data) t = 'a array
|}]

type t : immutable_data = int array
[%%expect.error {|
Line 1, characters 0-35:
1 | type t : immutable_data = int array
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "int array" is mutable_data
         because it is the primitive value type array.
       But the kind of type "int array" must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-35.
|}]

type 'a t : mutable_data = 'a array
[%%expect.error {|
Line 1, characters 0-35:
1 | type 'a t : mutable_data = 'a array
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a array" is mutable_data with 'a
         because it is the primitive value type array.
       But the kind of type "'a array" must be a subkind of mutable_data
         because of the definition of t at line 1, characters 0-35.
|}]

type t_test = int array require_portable
type t_test = int array require_many
type ('a : value mod portable) t_test = 'a array require_portable
(* CR layouts v2.8: fix in principal case. Internal ticket 5111 *)
[%%expect.principal {|
Line 1, characters 14-23:
1 | type t_test = int array require_portable
                  ^^^^^^^^^
Error: This type "int array" should be an instance of type
         "('a : value mod portable)"
       The kind of int array is mutable_data with int
         because it is the primitive value type array.
       But the kind of int array must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.

Line 2, characters 14-23:
2 | type t_test = int array require_many
                  ^^^^^^^^^
Error: This type "int array" should be an instance of type
         "('a : value mod many)"
       The kind of int array is mutable_data with int
         because it is the primitive value type array.
       But the kind of int array must be a subkind of value mod many
         because of the definition of require_many at line 13, characters 0-39.

Line 3, characters 40-48:
3 | type ('a : value mod portable) t_test = 'a array require_portable
                                            ^^^^^^^^
Error: This type "'a array" should be an instance of type
         "('b : value mod portable)"
       The kind of 'a array is mutable_data with 'a
         because it is the primitive value type array.
       But the kind of 'a array must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]
[%%expect.type {|
type t_test = int array require_portable
type t_test = int array require_many
type ('a : value mod portable) t_test = 'a array require_portable
|}]

type t_test = int array require_contended
[%%expect.error {|
Line 1, characters 14-23:
1 | type t_test = int array require_contended
                  ^^^^^^^^^
Error: This type "int array" should be an instance of type
         "('a : value mod contended)"
       The kind of int array is mutable_data
         because it is the primitive value type array.
       But the kind of int array must be a subkind of value mod contended
         because of the definition of require_contended at line 11, characters 0-49.
|}]
[%%expect.principal {|
Line 1, characters 14-23:
1 | type t_test = int array require_contended
                  ^^^^^^^^^
Error: This type "int array" should be an instance of type
         "('a : value mod contended)"
       The kind of int array is mutable_data with int
         because it is the primitive value type array.
       But the kind of int array must be a subkind of value mod contended
         because of the definition of require_contended at line 11, characters 0-49.
|}]

let foo (t : int array @ portable once) =
  use_many t;
  use_portable t
[%%expect.type {|
val foo : int array @ once portable -> unit
|}]

let foo (t : int array @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 54-55:
1 | let foo (t : int array @ contended) = use_uncontended t
                                                          ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

(* iarray *)
type t : immutable_data = int iarray
type t : mutable_data = int ref iarray
type 'a t : immutable_data with 'a = 'a iarray
type ('a : immutable_data) t : immutable_data = 'a iarray
[%%expect.type {|
type t = int iarray
type t = int ref iarray
type 'a t = 'a iarray
type ('a : immutable_data) t = 'a iarray
|}]

type 'a t : immutable_data = 'a iarray
[%%expect.error {|
Line 1, characters 0-38:
1 | type 'a t : immutable_data = 'a iarray
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a iarray" is immutable_data with 'a
         because it is the primitive value type iarray.
       But the kind of type "'a iarray" must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-38.
|}]

type t : immutable_data = int ref iarray
[%%expect.error {|
Line 1, characters 0-40:
1 | type t : immutable_data = int ref iarray
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "int ref iarray" is mutable_data
         because it is the primitive value type iarray.
       But the kind of type "int ref iarray" must be a subkind of
           immutable_data
         because of the definition of t at line 1, characters 0-40.
|}]

type t_test = int iarray require_portable
type t_test = int iarray require_many
type t_test = int iarray require_contended
type ('a : value mod portable) t_test = 'a iarray require_portable
(* CR layouts v2.8: fix in principal case. Internal ticket 5111 *)
[%%expect.principal {|
Line 1, characters 14-24:
1 | type t_test = int iarray require_portable
                  ^^^^^^^^^^
Error: This type "int iarray" should be an instance of type
         "('a : value mod portable)"
       The kind of int iarray is immutable_data with int
         because it is the primitive value type iarray.
       But the kind of int iarray must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.

Line 2, characters 14-24:
2 | type t_test = int iarray require_many
                  ^^^^^^^^^^
Error: This type "int iarray" should be an instance of type
         "('a : value mod many)"
       The kind of int iarray is immutable_data with int
         because it is the primitive value type iarray.
       But the kind of int iarray must be a subkind of value mod many
         because of the definition of require_many at line 13, characters 0-39.

Line 3, characters 14-24:
3 | type t_test = int iarray require_contended
                  ^^^^^^^^^^
Error: This type "int iarray" should be an instance of type
         "('a : value mod contended)"
       The kind of int iarray is immutable_data with int
         because it is the primitive value type iarray.
       But the kind of int iarray must be a subkind of value mod contended
         because of the definition of require_contended at line 11, characters 0-49.

Line 4, characters 40-49:
4 | type ('a : value mod portable) t_test = 'a iarray require_portable
                                            ^^^^^^^^^
Error: This type "'a iarray" should be an instance of type
         "('b : value mod portable)"
       The kind of 'a iarray is immutable_data with 'a
         because it is the primitive value type iarray.
       But the kind of 'a iarray must be a subkind of value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]
[%%expect.type {|
type t_test = int iarray require_portable
type t_test = int iarray require_many
type t_test = int iarray require_contended
type ('a : value mod portable) t_test = 'a iarray require_portable
|}]

type t_test = (unit -> unit) iarray require_portable
[%%expect.error {|
Line 1, characters 14-35:
1 | type t_test = (unit -> unit) iarray require_portable
                  ^^^^^^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) iarray" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) iarray is value non_float mod immutable
         because it is the primitive value type iarray.
       But the kind of (unit -> unit) iarray must be a subkind of
           value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]
[%%expect.principal {|
Line 1, characters 14-35:
1 | type t_test = (unit -> unit) iarray require_portable
                  ^^^^^^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) iarray" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) iarray is immutable_data with unit -> unit
         because it is the primitive value type iarray.
       But the kind of (unit -> unit) iarray must be a subkind of
           value mod portable
         because of the definition of require_portable at line 12, characters 0-47.
|}]

type t_test = int iarray require_global
[%%expect.error {|
Line 1, characters 14-24:
1 | type t_test = int iarray require_global
                  ^^^^^^^^^^
Error: This type "int iarray" should be an instance of type
         "('a : value mod global)"
       The kind of int iarray is immutable_data
         because it is the primitive value type iarray.
       But the kind of int iarray must be a subkind of value mod global
         because of the definition of require_global at line 9, characters 0-43.
|}]
[%%expect.principal {|
Line 1, characters 14-24:
1 | type t_test = int iarray require_global
                  ^^^^^^^^^^
Error: This type "int iarray" should be an instance of type
         "('a : value mod global)"
       The kind of int iarray is immutable_data with int
         because it is the primitive value type iarray.
       But the kind of int iarray must be a subkind of value mod global
         because of the definition of require_global at line 9, characters 0-43.
|}]

let foo (t : int iarray @ contended portable once) =
  use_many t;
  use_uncontended t;
  use_portable t
[%%expect.type {|
val foo : int iarray @ once portable contended -> unit
|}]

let foo (t : int iarray @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 46-47:
1 | let foo (t : int iarray @ local) = use_global t [@nontail]
                                                  ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
