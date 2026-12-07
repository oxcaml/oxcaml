(* TEST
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

(***********************************************************************)
type u = { x : int; y : int }
type t : immutable_data = { z : u }

type t_test = t require_portable

type t_test = t require_global
[%%expect.error {|
Line 23, characters 14-15:
23 | type t_test = t require_global
                   ^
Error: This type "t" should be an instance of type "('a : value mod global)"
       The kind of t is immutable_data
         because of the definition of t at line 19, characters 0-35.
       But the kind of t must be a subkind of value mod global
         because of the definition of require_global at line 9, characters 0-43.
|}]

let foo (t : t @ contended) = use_uncontended t

let foo (t : t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 3, characters 37-38:
3 | let foo (t : t @ local) = use_global t [@nontail]
                                         ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(***********************************************************************)
type u = { x : int; y : int }
type t = { z : u }

type t_test = t require_contended

type t_test = t require_aliased
[%%expect.error {|
Line 6, characters 14-15:
6 | type t_test = t require_aliased
                  ^
Error: This type "t" should be an instance of type "('a : value mod aliased)"
       The kind of t is immutable_data
         because of the definition of t at line 2, characters 0-18.
       But the kind of t must be a subkind of value mod aliased
         because of the definition of require_aliased at line 10, characters 0-45.
|}]

let foo (t : t @ once) = use_many t

let foo (t : t @ aliased) = use_unique t
[%%expect.error {|
Line 3, characters 39-40:
3 | let foo (t : t @ aliased) = use_unique t
                                           ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type u = Foo of int | Bar of string
type t = Baz of u * int

let foo (t : t @ contended) = use_uncontended t

let foo (t : t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 6, characters 37-38:
6 | let foo (t : t @ local) = use_global t [@nontail]
                                         ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(***********************************************************************)
type u = Foo of int
type t = { z : u }

let foo (t : t @ contended) = use_uncontended t

let foo (t : t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 6, characters 37-38:
6 | let foo (t : t @ local) = use_global t [@nontail]
                                         ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(***********************************************************************)
type ('a : immutable_data) t : immutable_data = { x : 'a list }

type ('a : immutable_data) t = { x : 'a list }

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : int t @ contended) = use_uncontended t

let foo (t : int ref t @ contended) = use_uncontended t
[%%expect.error {|
Line 9, characters 13-20:
9 | let foo (t : int ref t @ contended) = use_uncontended t
                 ^^^^^^^
Error: This type "int ref" should be an instance of type "('a : immutable_data)"
       The kind of int ref is mutable_data.
       But the kind of int ref must be a subkind of immutable_data
         because of the definition of t at line 3, characters 0-46.
|}]

let foo (t : int t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 41-42:
1 | let foo (t : int t @ local) = use_global t [@nontail]
                                             ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(***********************************************************************)

type 'a t : value mod contended with 'a =
  { a : 'a
  ; f1 : int -> int
  ; f2 : int -> string
  ; f3 : string -> int
  ; f4 : int -> int
  ; f5 : int -> int
  ; f6 : int -> int
  }

let foo (t : int t @ contended) = use_uncontended t

let foo (t : int t @ nonportable) = use_portable t
[%%expect.error {|
Line 13, characters 49-50:
13 | let foo (t : int t @ nonportable) = use_portable t
                                                      ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

let foo (t : int ref t @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 54-55:
1 | let foo (t : int ref t @ contended) = use_uncontended t
                                                          ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

(***********************************************************************)
type 'a u = 'a list
type 'a t = { x : 'a u }

let foo (t : int t @ contended) = use_uncontended t

let foo (t : _ t @ contended) = use_uncontended t
[%%expect.error {|
Line 6, characters 48-49:
6 | let foo (t : _ t @ contended) = use_uncontended t
                                                    ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (t : int ref t @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 54-55:
1 | let foo (t : int ref t @ contended) = use_uncontended t
                                                          ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (t : int t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 41-42:
1 | let foo (t : int t @ local) = use_global t [@nontail]
                                             ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(***********************************************************************)
type 'a t = Empty | Cons of 'a * 'a t

let foo (t : int t @ contended) = use_uncontended t

let foo (t : _ t @ contended) = use_uncontended t
[%%expect.error {|
Line 5, characters 48-49:
5 | let foo (t : _ t @ contended) = use_uncontended t
                                                    ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (t : int t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 41-42:
1 | let foo (t : int t @ local) = use_global t [@nontail]
                                             ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

(***********************************************************************)
type ('a : immutable_data) t : immutable_data = Empty | Cons of 'a * 'a t

let foo (t : int t @ contended) = use_uncontended t

let foo (t : int ref t @ contended) = use_uncontended t
[%%expect.error {|
Line 5, characters 13-20:
5 | let foo (t : int ref t @ contended) = use_uncontended t
                 ^^^^^^^
Error: This type "int ref" should be an instance of type "('a : immutable_data)"
       The kind of int ref is mutable_data.
       But the kind of int ref must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-73.
|}]

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 43-44:
1 | let foo (t : int t @ aliased) = use_unique t
                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a t = { x : 'a; y : int }
type nonrec ('a : immutable_data) t : immutable_data = 'a t

let foo (t : int t @ contended) = use_uncontended t

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 8, characters 43-44:
8 | let foo (t : int t @ aliased) = use_unique t
                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a t : immutable_data with 'a = { head : 'a; tail : 'a t option }

type 'a t = { head : 'a; tail : 'a t option }

let foo (t : int t @ contended) = use_uncontended t

let foo (t : _ t @ contended) = use_uncontended t
[%%expect.error {|
Line 7, characters 48-49:
7 | let foo (t : _ t @ contended) = use_uncontended t
                                                    ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 43-44:
1 | let foo (t : int t @ aliased) = use_unique t
                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type t : immutable_data = None | Some of u
and u : immutable_data = None | Some of t

let foo (t : t @ contended) = use_uncontended t

let foo (t : t @ aliased) = use_unique t
[%%expect.error {|
Line 6, characters 39-40:
6 | let foo (t : t @ aliased) = use_unique t
                                           ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a t : immutable_data = None | Some of 'a u
and 'a u : immutable_data = None | Some of 'a t

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 6, characters 43-44:
6 | let foo (t : int t @ aliased) = use_unique t
                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a t = Value of 'a | Some of 'a u
and 'a u = None | Some of 'a t

let foo (t : int t @ contended) = use_uncontended t

let foo (t : _ t @ contended) = use_uncontended t
[%%expect.error {|
Line 6, characters 48-49:
6 | let foo (t : _ t @ contended) = use_uncontended t
                                                    ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 43-44:
1 | let foo (t : int t @ aliased) = use_unique t
                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type t : immutable_data = int list list

let foo (t : t @ contended) = use_uncontended t

let foo (t : t @ aliased) = use_unique t
[%%expect.error {|
Line 5, characters 39-40:
5 | let foo (t : t @ aliased) = use_unique t
                                           ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type t : immutable_data = int list list list list

(***********************************************************************)
type t : immutable_data = int list list list list list list list list list list list list list list list list list list list list list list list list

type t = int list list list list list list list list list list list list list list list list list list list list list list list list

let foo (t : t @ contended) = use_uncontended t

let foo (t : t @ aliased) = use_unique t
[%%expect.error {|
Line 10, characters 39-40:
10 | let foo (t : t @ aliased) = use_unique t
                                            ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a t = Empty | Cons of { mutable head : 'a; tail : 'a t }


let foo (t : int t @ nonportable) = use_portable t

let foo (t : _ t @ nonportable) = use_portable t
[%%expect.error {|
Line 6, characters 47-48:
6 | let foo (t : _ t @ nonportable) = use_portable t
                                                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

let foo (t : int t @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 50-51:
1 | let foo (t : int t @ contended) = use_uncontended t
                                                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

(***********************************************************************)
type 'a t : immutable_data = Flat | Nested of 'a t t

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : _ t @ aliased) = use_unique t
[%%expect.error {|
Line 5, characters 41-42:
5 | let foo (t : _ t @ aliased) = use_unique t
                                             ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type ('a : immutable_data) t = Flat | Nested of 'a t t
(* CR layouts v2.8: fix this. Internal ticket 6480 *)
(* This fails in principal mode due to the ('a : immutable_data) constraint *)

type ('a : immutable_data) t : immutable_data = Flat | Nested of 'a t t

let foo (t : int t @ contended) = use_uncontended t

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : _ t @ aliased) = use_unique t
[%%expect.error {|
Line 11, characters 41-42:
11 | let foo (t : _ t @ aliased) = use_unique t
                                              ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a u : immutable_data with 'a
type t = { x : int u; y : string u }

let foo (t : t @ contended) = use_uncontended t

let foo (t : t @ aliased) = use_unique t
[%%expect.error {|
Line 6, characters 39-40:
6 | let foo (t : t @ aliased) = use_unique t
                                           ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a u
type 'a t =
  | None
  | Some of ('a * 'a) t u

let foo (t : int t @ contended) = use_uncontended t
[%%expect.error {|
Line 6, characters 50-51:
6 | let foo (t : int t @ contended) = use_uncontended t
                                                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

(***********************************************************************)
type 'a u : immutable_data with 'a
type 'a t =
  | None
  | Some of ('a * 'a) t u

let foo (t : int t @ contended) = use_uncontended t

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 10, characters 43-44:
10 | let foo (t : int t @ aliased) = use_unique t
                                                ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a t =
  | None
  | Some of ('a * 'a) t

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : int t @ contended) = use_uncontended t

(* Even this is safe because 'a cannot appear in 'a t *)
let foo (t : (int ref) t @ contended) = use_uncontended t

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 12, characters 43-44:
12 | let foo (t : int t @ aliased) = use_unique t
                                                ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a t =
  | Leaf of 'a
  | Some of ('a * 'a) t

let foo (t : int t @ contended) = use_uncontended t

let foo (t : (int ref) t @ contended) = use_uncontended t
[%%expect.error {|
Line 7, characters 56-57:
7 | let foo (t : (int ref) t @ contended) = use_uncontended t
                                                            ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (t : _ t @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 48-49:
1 | let foo (t : _ t @ contended) = use_uncontended t
                                                    ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

(***********************************************************************)
type 'a t =
| None
| Some of 'a t * 'a t

let foo (t : _ t @ contended) = use_uncontended t

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 7, characters 43-44:
7 | let foo (t : int t @ aliased) = use_unique t
                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]

(***********************************************************************)
type 'a rose_tree = Node of 'a * 'a rose_tree list

let f (x : int rose_tree @ contended) = use_uncontended x

let f (x : int ref rose_tree @ contended) = use_uncontended x
[%%expect.error {|
Line 5, characters 60-61:
5 | let f (x : int ref rose_tree @ contended) = use_uncontended x
                                                                ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let f (x : int rose_tree @ nonportable) = use_portable x

let f (x : (int -> int) rose_tree @ nonportable) = use_portable x
[%%expect.error {|
Line 3, characters 64-65:
3 | let f (x : (int -> int) rose_tree @ nonportable) = use_portable x
                                                                    ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

type 'a rose_tree2 =
  | Empty
  | Leaf of 'a
  | Branch of 'a rose_tree2 list

let f (x : int rose_tree2 @ contended) = use_uncontended x

let f (x : int ref rose_tree2 @ contended) = use_uncontended x
[%%expect.error {|
Line 8, characters 61-62:
8 | let f (x : int ref rose_tree2 @ contended) = use_uncontended x
                                                                 ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let f (x : int rose_tree2 @ nonportable) = use_portable x

let f (x : (int -> int) rose_tree2 @ nonportable) = use_portable x
[%%expect.error {|
Line 3, characters 65-66:
3 | let f (x : (int -> int) rose_tree2 @ nonportable) = use_portable x
                                                                     ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(***********************************************************************)
(* Infer requirements on the dependencies of composite kinds. *)

let require_portability : ('a : value mod portable). 'a -> unit = fun _ -> ()

let portable_pair x y = require_portability (x, y)

let portable_nested x y = require_portability (Option.Some [x], y)

type ('a, 'b) masked = { masked : 'a @@ portable; plain : 'b }

let portable_record (x : ('a, 'b) masked) = require_portability x

let masked_function (x : (int -> int, int) masked) = portable_record x

let masked_plain (x : (int, int -> int) masked) = portable_record x
[%%expect.error {|
Line 13, characters 66-67:
13 | let masked_plain (x : (int, int -> int) masked) = portable_record x
                                                                       ^
Error: The value "x" has type "(int, int -> int) masked"
       but an expression was expected of type "(int, 'a) masked"
       The kind of int -> int is value non_float mod aliased immutable
         because it's a function type.
       But the kind of int -> int must be a subkind of value mod portable
         because of the definition of portable_record at line 9, characters 20-65.
|}]

type 'a shared = { ignored : 'a @@ portable; required : 'a }
let portable_shared (x : 'a shared) = require_portability x

let rigid (type a) (x : a option) = require_portability x
[%%expect.error {|
Line 4, characters 56-57:
4 | let rigid (type a) (x : a option) = require_portability x
                                                            ^
Error: The value "x" has type "a option" but an expression was expected of type
         "('a : value mod portable)"
       The kind of a option is immutable_data with a
         because it's a boxed variant type.
       But the kind of a option must be a subkind of value mod portable
         because of the definition of require_portability at line 1, characters 4-23.
|}]

let universal : 'a. 'a option -> unit = fun x -> require_portability x
[%%expect.error {|
Line 1, characters 40-70:
1 | let universal : 'a. 'a option -> unit = fun x -> require_portability x
                                            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'b option -> unit" which is less general than
         "'a. 'a option -> unit"
       The kind of 'a is value
         because it is or unifies with an unannotated universal variable.
       But the kind of 'a must be a subkind of value mod portable
         because of the definition of require_portability at line 1, characters 4-23.
|}]

let identity x = x
let portable_instance x = require_portability (Option.Some (identity x))
let function_instance = identity (fun x -> x)
[%%expect.error {|
Line 3, characters 4-21:
3 | let function_instance = identity (fun x -> x)
        ^^^^^^^^^^^^^^^^^
Error: The type of this expression, "'_weak1 -> '_weak1",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]

let weak = ref Option.None

let rejected () = require_portability (!weak, fun x -> x)
[%%expect.error {|
Line 3, characters 46-56:
3 | let rejected () = require_portability (!weak, fun x -> x)
                                                  ^^^^^^^^^^
Error:
       The kind of 'a -> 'b is value non_float mod aliased immutable
         because it's a function type.
       But the kind of 'a -> 'b must be a subkind of
           value_or_null mod portable
         because of the definition of require_portability at line 1, characters 4-23.
|}]

let () = weak := Option.Some (fun x -> x)
[%%expect.error {|
Line 1, characters 29-41:
1 | let () = weak := Option.Some (fun x -> x)
                                 ^^^^^^^^^^^^
Error:
       The kind of 'a -> 'b is value non_float mod aliased immutable
         because it's a function type.
       But the kind of 'a -> 'b must be a subkind of any mod portable
         because of the definition of require_portability at line 1, characters 4-23.
|}]

let portable_tree (x : 'a rose_tree2) = require_portability x

let nonportable_pair () = portable_pair (fun x -> x) 0
[%%expect.error {|
Line 3, characters 40-52:
3 | let nonportable_pair () = portable_pair (fun x -> x) 0
                                            ^^^^^^^^^^^^
Error:
       The kind of 'a -> 'b is value non_float mod aliased immutable
         because it's a function type.
       But the kind of 'a -> 'b must be a subkind of
           value_or_null mod portable
         because of the definition of portable_pair at line 3, characters 18-50.
|}]

type 'a option_alias = 'a option
let portable_alias (x : 'a option_alias) = require_portability x

let required_list (x : 'a list require_portable) = x

let require_contention : ('a : value mod contended). 'a -> unit = fun _ -> ()
let portable_contended x =
  require_portability (Option.Some x);
  require_contention [x]

type ('a : bits64, 'b) boxed_bits = { bits : 'a; other : 'b }
let portable_bits (x : ('a, 'b) boxed_bits) = require_portability x

type _ witness = Int : int witness
let portable_gadt (type a) (w : a witness) (x : a option) =
  match w with Int -> require_portability (x, Option.None)

let outside_gadt (type a) (w : a witness) (x : a option) =
  (match w with Int -> require_portability (x, Option.None));
  require_portability x
[%%expect.error {|
Line 20, characters 22-23:
20 |   require_portability x
                           ^
Error: The value "x" has type "a option" but an expression was expected of type
         "('a : value mod portable)"
       The kind of a option is immutable_data with a
         because it's a boxed variant type.
       But the kind of a option must be a subkind of value mod portable
         because of the definition of require_portability at line 1, characters 4-23.
|}]

module Abstract : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t = 'a option
end
let portable_abstract (x : 'a Abstract.t) = require_portability x

let contended_portable x =
  require_contention [x];
  require_portability (Option.Some x)

(* Kind computation can copy type variables, as for the polymorphic field
   below. Only variables of the checked type itself may be refined. *)
type ('a : value mod portable) portable
type 'a poly = { poly : ('b : value mod portable). 'a * 'b option }
type bad = (int -> int) poly portable
[%%expect.error {|
Line 16, characters 11-28:
16 | type bad = (int -> int) poly portable
                ^^^^^^^^^^^^^^^^^
Error: This type "(int -> int) poly" should be an instance of type
         "('a : value mod portable)"
       The kind of (int -> int) poly is value non_float mod portable with 'a
         because of the definition of poly at line 15, characters 0-67.
       But the kind of (int -> int) poly must be a subkind of
           value mod portable
         because of the definition of portable at line 14, characters 0-39.
|}]

let id_portable : ('a : value mod portable). 'a -> 'a = fun x -> x
let escape (g : int -> int) = id_portable { poly = (g, None) }
[%%expect.error {|
Line 2, characters 42-62:
2 | let escape (g : int -> int) = id_portable { poly = (g, None) }
                                              ^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(int -> int) poly"
       but an expression was expected of type "('a : value mod portable)"
       The kind of (int -> int) poly is value non_float mod portable with 'a
         because of the definition of poly at line 15, characters 0-67.
       But the kind of (int -> int) poly must be a subkind of
           value mod portable
         because of the definition of id_portable at line 1, characters 4-15.
|}]

let portable_poly (x : 'a poly) = require_portability x
[%%expect.error {|
Line 1, characters 54-55:
1 | let portable_poly (x : 'a poly) = require_portability x
                                                          ^
Error: The value "x" has type "'a poly" but an expression was expected of type
         "('b : value mod portable)"
       The kind of 'a poly is value non_float mod portable with 'a
         because of the definition of poly at line 15, characters 0-67.
       But the kind of 'a poly must be a subkind of value mod portable
         because of the definition of require_portability at line 1, characters 4-23.
|}]

(* The same, reaching the polymorphic field by unboxing. *)
type 'a poly_unboxed =
  { poly_unboxed : ('b : value mod portable). 'a * 'b option }
[@@unboxed]
let portable_poly_unboxed (x : 'a poly_unboxed) = id_portable x
let escape_unboxed g = portable_poly_unboxed { poly_unboxed = (g, None) }
let escaped_unboxed = escape_unboxed (fun x -> x)
[%%expect.error {|
Line 6, characters 37-49:
6 | let escaped_unboxed = escape_unboxed (fun x -> x)
                                         ^^^^^^^^^^^^
Error:
       The kind of 'a -> 'b is value non_float mod aliased immutable
         because it's a function type.
       But the kind of 'a -> 'b must be a subkind of value mod portable
         because of the definition of escape_unboxed at line 5, characters 19-73.
|}]

type 'a unboxed = { v : 'a } [@@unboxed]
type 'a unboxed_list : immutable_data = 'a unboxed list
let portable_unboxed x = require_portability [{ v = x }]

(* Declaration parameters are not refined after their uses are checked. *)
type 'a late : immutable_data = 'a list
and late_use = (int -> int) late
[%%expect.error {|
Line 7, characters 15-32:
7 | and late_use = (int -> int) late
                   ^^^^^^^^^^^^^^^^^
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The kind of int -> int is value non_float mod aliased immutable
           because it's a function type.
         But the kind of int -> int must be a subkind of
             value mod forkable unyielding many stateless immutable
           because of the definition of late at line 6, characters 0-39.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
