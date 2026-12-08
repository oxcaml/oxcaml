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

let cross_global : ('a : value mod global) -> unit = fun _ -> ()
let cross_aliased : ('a : value mod aliased) -> unit = fun _ -> ()
let cross_contended : ('a : value mod contended) -> unit = fun _ -> ()
let cross_portable : ('a : value mod portable) -> unit = fun _ -> ()
let cross_many : ('a : value mod many) -> unit = fun _ -> ()
let cross_nonnull : ('a : value mod non_null) -> unit = fun _ -> ()
let cross_external : ('a : value mod external_) -> unit = fun _ -> ()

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
val cross_global : ('a : value mod global). 'a -> unit
val cross_aliased : ('a : value mod aliased). 'a -> unit
val cross_contended : ('a : value mod contended). 'a -> unit
val cross_portable : ('a : value mod portable). 'a -> unit
val cross_many : ('a : value mod many). 'a -> unit
val cross_nonnull : 'a -> unit
val cross_external : ('a : value mod external_). 'a -> unit
type ('a : value mod global) require_global
type ('a : value mod aliased) require_aliased
type ('a : value mod contended) require_contended
type ('a : value mod portable) require_portable
type ('a : value mod many) require_many
type 'a require_nonnull
type ('a : value mod external_) require_external
|}]

(**** Test 1: Annotations without "with" are accepted when appropriate ****)

(* immutable records *)
type t : immutable_data = { x : int }
type t : immutable_data = { x : int; y : string }
type 'a t : immutable_data = { x : int; y : string }
type ('a : immutable_data) t : immutable_data = { x : 'a }
type ('a : immutable_data) t : immutable_data = { x : 'a; y : 'a; z : int }
type ('a : immutable_data, 'b : immutable_data) t : immutable_data = { x : 'a; y : 'b }
type ('a : immutable_data, 'b) t : immutable_data = { x : 'a }
type t : immutable_data = { x : int option }
type ('a : immutable_data) t : immutable_data = { x : 'a option }
[%%expect.type {|
type t = { x : int; }
type t = { x : int; y : string; }
type 'a t = { x : int; y : string; }
type ('a : immutable_data) t = { x : 'a; }
type ('a : immutable_data) t = { x : 'a; y : 'a; z : int; }
type ('a : immutable_data, 'b : immutable_data) t = { x : 'a; y : 'b; }
type ('a : immutable_data, 'b) t = { x : 'a; }
type t = { x : int option; }
type ('a : immutable_data) t = { x : 'a option; }
|}]

(* atomic or immutable records annotated as sync *)
type t : sync_data = { mutable x : int [@atomic] }
type t : sync_data = { x : int; y : int; mutable z : int [@atomic] }
type t : sync_data = { mutable x : int Atomic.t [@atomic] }
type t : sync_data = { x : int }
type ('a : sync_data) t : sync_data = { x : 'a }
type ('a : immutable_data) t : sync_data = { x : 'a }
type t : sync_data = { x : int Atomic.t; y : string }
type ('a : sync_data) t : sync_data = { x : 'a option }
[%%expect.type {|
type t = { mutable x : int [@atomic]; }
type t = { x : int; y : int; mutable z : int [@atomic]; }
type t = { mutable x : int Atomic.t [@atomic]; }
type t = { x : int; }
type ('a : sync_data) t = { x : 'a; }
type ('a : immutable_data) t = { x : 'a; }
type t = { x : int Atomic.t; y : string; }
type ('a : sync_data) t = { x : 'a option; }
|}]

(* mutable or immutable records annotated as mutable *)
type t : mutable_data = { mutable x : int }
type t : mutable_data = { x : int; y : int; mutable z : int }
type t : mutable_data = { mutable x : int ref }
type t : mutable_data = { x : int }
type t : mutable_data = { mutable x : int [@atomic] }
type t : mutable_data = { mutable x : int ref [@atomic] }
type ('a : mutable_data) t : mutable_data = { x : 'a }
type ('a : sync_data) t : mutable_data = { x : 'a }
type ('a : immutable_data) t : mutable_data = { x : 'a }
type t : mutable_data = { x : int ref; y : string }
type ('a : mutable_data) t : mutable_data = { x : 'a option }
[%%expect.type {|
type t = { mutable x : int; }
type t = { x : int; y : int; mutable z : int; }
type t = { mutable x : int ref; }
type t = { x : int; }
type t = { mutable x : int [@atomic]; }
type t = { mutable x : int ref [@atomic]; }
type ('a : mutable_data) t = { x : 'a; }
type ('a : sync_data) t = { x : 'a; }
type ('a : immutable_data) t = { x : 'a; }
type t = { x : int ref; y : string; }
type ('a : mutable_data) t = { x : 'a option; }
|}]

(* annotations that aren't mutable_data, sync_data, or immutable_data *)
type t : value mod contended = { x : unit -> unit }
type 'a t : value mod contended = { x : 'a -> 'a }
type ('a : value mod contended portable, 'b : value mod portable) t : value mod portable
    = { x : 'a; y : 'b }
type ('a : value mod many) t : value mod many = { x : 'a }
type t : value mod contended portable = { x : int }
type ('a : value mod portable many) t : value mod many = { mutable x : 'a }
type 'a t : value mod non_null = { x : 'a }
[%%expect.type {|
type t = { x : unit -> unit; }
type 'a t = { x : 'a -> 'a; }
type ('a : value mod portable contended, 'b : value mod portable) t = {
  x : 'a;
  y : 'b;
}
type ('a : value mod many) t = { x : 'a; }
type t = { x : int; }
type ('a : value mod many portable) t = { mutable x : 'a; }
type 'a t = { x : 'a; }
|}]

(* bad annotations *)
type 'a t : immutable_data = { x : 'a }
[%%expect.error {|
Line 1, characters 0-39:
1 | type 'a t : immutable_data = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]

type 'a t : immutable_data = { mutable x : 'a }
[%%expect.error {|
Line 1, characters 0-47:
1 | type 'a t : immutable_data = { mutable x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         contention: mod uncontended ≰ mod contended
         portability: mod portable with 'a ≰ mod portable
         statefulness: mod stateless with 'a ≰ mod stateless
         visibility: mod read_write ≰ mod immutable
|}]

type t : immutable_data = { x : int ref }
[%%expect.error {|
Line 1, characters 0-41:
1 | type t : immutable_data = { x : int ref }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]

type t : immutable_data = { x : unit -> unit }
[%%expect.error {|
Line 1, characters 0-46:
1 | type t : immutable_data = { x : unit -> unit }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value non_float mod immutable
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]

type 'a t : immutable_data = { x : 'a option }
[%%expect.error {|
Line 1, characters 0-46:
1 | type 'a t : immutable_data = { x : 'a option }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]

type t : immutable_data = { x : int; y : int; mutable z : int }
[%%expect.error {|
Line 1, characters 0-63:
1 | type t : immutable_data = { x : int; y : int; mutable z : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]

type t : mutable_data = { x : unit -> unit }
[%%expect.error {|
Line 1, characters 0-44:
1 | type t : mutable_data = { x : unit -> unit }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value non_float mod immutable
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of mutable_data
         because of the annotation on the declaration of the type t.
|}]

type ('a : value mod portable) t : value mod many = { x : 'a }
[%%expect.error {|
Line 1, characters 0-62:
1 | type ('a : value mod portable) t : value mod many = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod many
         because of the annotation on the declaration of the type t.
|}]

type ('a : value mod global) t : value mod global = { x : 'a }
[%%expect.error {|
Line 1, characters 0-62:
1 | type ('a : value mod global) t : value mod global = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
|}]

type ('a : value mod aliased) t : value mod aliased = { x : 'a }
[%%expect.error {|
Line 1, characters 0-64:
1 | type ('a : value mod aliased) t : value mod aliased = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod aliased
         because of the annotation on the declaration of the type t.
|}]

type ('a : value mod external_) t : value mod external_ = { x : 'a }
[%%expect.error {|
Line 1, characters 0-68:
1 | type ('a : value mod external_) t : value mod external_ = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod external_
         because of the annotation on the declaration of the type t.
|}]

type t : sync_data = { mutable x : int ref [@atomic] }
[%%expect.error {|
Line 1, characters 0-54:
1 | type t : sync_data = { mutable x : int ref [@atomic] }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of sync_data
         because of the annotation on the declaration of the type t.
|}]

type ('a : mutable_data) t : sync_data = { mutable x : 'a [@atomic] }
[%%expect.error {|
Line 1, characters 0-69:
1 | type ('a : mutable_data) t : sync_data = { mutable x : 'a [@atomic] }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is sync_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of sync_data
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         contention: mod contended with 'a ≰ mod contended
|}]

(**** Test 2: Annotations with "with" are accepted when appropriate ****)
type 'a t : immutable_data with 'a = { x : int }
type 'a t : immutable_data with 'a = { x : 'a }
type 'a t : sync_data with 'a = { mutable x : 'a [@atomic] }
type 'a t : mutable_data with 'a = { mutable x : 'a }
type 'a t : mutable_data with 'a = { x : 'a ref }
type ('a, 'b) t : immutable_data with 'a with 'b = { x : 'a; y : 'b; z : 'a }
type ('a, 'b) t : mutable_data with 'a with 'b = { x : 'a; y : 'b; mutable z : 'a }
type 'a t : value mod contended with 'a = { x : unit -> unit; y : 'a }
type 'a t : immutable_data with 'a = { x : int }
type 'a t : value mod contended with 'a = { x : int }
type 'a t : immutable_data with 'a = { x : 'a option }
type 'a t : immutable_data with 'a -> 'a = { x : 'a -> 'a }
[%%expect.type {|
type 'a t = { x : int; }
type 'a t = { x : 'a; }
type 'a t = { mutable x : 'a [@atomic]; }
type 'a t = { mutable x : 'a; }
type 'a t = { x : 'a ref; }
type ('a, 'b) t = { x : 'a; y : 'b; z : 'a; }
type ('a, 'b) t = { x : 'a; y : 'b; mutable z : 'a; }
type 'a t = { x : unit -> unit; y : 'a; }
type 'a t = { x : int; }
type 'a t = { x : int; }
type 'a t = { x : 'a option; }
type 'a t = { x : 'a -> 'a; }
|}]

type 'a t : immutable_data with 'a = { mutable x : 'a }
[%%expect.error {|
Line 1, characters 0-55:
1 | type 'a t : immutable_data with 'a = { mutable x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data with 'a
         because of the annotation on the declaration of the type t.

       The first mode-crosses less than the second along:
         contention: mod uncontended ≰ mod contended with 'a
         visibility: mod read_write ≰ mod immutable with 'a
|}]

type 'a t : immutable_data with 'a = { x : 'a -> 'a }
[%%expect.error {|
Line 1, characters 0-53:
1 | type 'a t : immutable_data with 'a = { x : 'a -> 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is value non_float mod immutable
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data with 'a
         because of the annotation on the declaration of the type t.
|}]

type 'a t : value mod global with 'a = { x : 'a }
[%%expect.error {|
Line 1, characters 0-49:
1 | type 'a t : value mod global with 'a = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod global with 'a
         because of the annotation on the declaration of the type t.
|}]

type 'a t : value mod aliased with 'a = { x : 'a }
[%%expect.error {|
Line 1, characters 0-50:
1 | type 'a t : value mod aliased with 'a = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod aliased with 'a
         because of the annotation on the declaration of the type t.
|}]

type 'a t : value mod external_ with 'a = { x : 'a }
[%%expect.error {|
Line 1, characters 0-52:
1 | type 'a t : value mod external_ with 'a = { x : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with 'a
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of
           value mod external_ with 'a
         because of the annotation on the declaration of the type t.
|}]

(**** Test 3: Record values cross when appropriate ****)

type t = { x : int }
let foo (t : t @ nonportable contended once) =
  use_portable t;
  use_uncontended t;
  use_many t
[%%expect.type {|
type t = { x : int; }
val foo : t @ once contended -> unit
|}]

let foo (t : t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (t : t @ local) = use_global t [@nontail]
                                         ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let foo (t : t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 39-40:
1 | let foo (t : t @ aliased) = use_unique t
                                           ^
Error: This value is "aliased" but is expected to be "unique".
|}]

type t = { mutable x : int }
let foo (t : t @ nonportable once) =
  use_portable t;
  use_many t
[%%expect.type {|
type t = { mutable x : int; }
val foo : t @ once -> unit
|}]

let foo (t : t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (t : t @ local) = use_global t [@nontail]
                                         ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let foo (t : t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 39-40:
1 | let foo (t : t @ aliased) = use_unique t
                                           ^
Error: This value is "aliased" but is expected to be "unique".
|}]

let foo (t : t @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 46-47:
1 | let foo (t : t @ contended) = use_uncontended t
                                                  ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

type 'a t = { x : 'a }
let foo (t : int t @ nonportable contended once) =
  use_portable t;
  use_uncontended t;
  use_many t
[%%expect.type {|
type 'a t = { x : 'a; }
val foo : int t @ once contended -> unit
|}]

let foo (t : int t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 41-42:
1 | let foo (t : int t @ local) = use_global t [@nontail]
                                             ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let foo (t : int t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 43-44:
1 | let foo (t : int t @ aliased) = use_unique t
                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]

type 'a t = { x : 'a }

let foo (t : _ t @ nonportable) = use_portable t
[%%expect.error {|
Line 3, characters 47-48:
3 | let foo (t : _ t @ nonportable) = use_portable t
                                                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
type 'a t = { x : 'a; }
|}]

let foo (t : _ t @ contended) = use_uncontended t
[%%expect.error {|
Line 1, characters 48-49:
1 | let foo (t : _ t @ contended) = use_uncontended t
                                                    ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (t : _ t @ once) = use_many t
[%%expect.error {|
Line 1, characters 36-37:
1 | let foo (t : _ t @ once) = use_many t
                                        ^
Error: This value is "once" but is expected to be "many".
|}]

let foo (t : _ t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 39-40:
1 | let foo (t : _ t @ local) = use_global t [@nontail]
                                           ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let foo (t : _ t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 41-42:
1 | let foo (t : _ t @ aliased) = use_unique t
                                             ^
Error: This value is "aliased" but is expected to be "unique".
|}]

type 'a t = { x : 'a }
let foo (t : ('a : immutable_data) t @ nonportable contended once) =
  use_portable t;
  use_uncontended t;
  use_many t
(* CR layouts v2.8: fix principal case. Internal ticket 5111 *)
[%%expect.principal {|
type 'a t = { x : 'a; }

Line 3, characters 15-16:
3 |   use_portable t;
                   ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
type 'a t = { x : 'a; }
val foo : ('a : immutable_data). 'a t @ once contended -> unit
|}]

let foo (t : ('a : immutable_data) t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 59-60:
1 | let foo (t : ('a : immutable_data) t @ local) = use_global t [@nontail]
                                                               ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let foo (t : ('a : immutable_data) t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 61-62:
1 | let foo (t : ('a : immutable_data) t @ aliased) = use_unique t
                                                                 ^
Error: This value is "aliased" but is expected to be "unique".
|}]

type ('a : immutable_data) t = { x : 'a }
let foo (t : _ t @ nonportable contended once) =
  use_portable t;
  use_uncontended t;
  use_many t
(* CR layouts v2.8: fix principal case. Internal ticket 5111 *)
[%%expect.principal {|
type ('a : immutable_data) t = { x : 'a; }

Line 3, characters 15-16:
3 |   use_portable t;
                   ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
type ('a : immutable_data) t = { x : 'a; }
val foo : ('a : immutable_data). 'a t @ once contended -> unit
|}]

let foo (t : _ t @ local) = use_global t [@nontail]
[%%expect.error {|
Line 1, characters 39-40:
1 | let foo (t : _ t @ local) = use_global t [@nontail]
                                           ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let foo (t : _ t @ aliased) = use_unique t
[%%expect.error {|
Line 1, characters 41-42:
1 | let foo (t : _ t @ aliased) = use_unique t
                                             ^
Error: This value is "aliased" but is expected to be "unique".
|}]

type 'a t = { x : 'a }
let foo (t : (unit -> unit) t @ contended) = use_uncontended t
[%%expect.type {|
type 'a t = { x : 'a; }
val foo : (unit -> unit) t @ contended -> unit
|}]

let foo (t : (unit -> unit) t @ nonportable) = use_portable t
[%%expect.error {|
Line 1, characters 60-61:
1 | let foo (t : (unit -> unit) t @ nonportable) = use_portable t
                                                                ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(**** Test 4: Record types satisfy type constraints when appropriate ****)
type t = { x : int; y : string }
let t = { x = 10; y = "hello" }
let () =
  cross_many t;
  cross_portable t;
  cross_contended t
[%%expect.type {|
type t = { x : int; y : string; }
val t : t
|}]

let () = cross_global t
[%%expect.error {|
Line 1, characters 22-23:
1 | let () = cross_global t
                          ^
Error: The value "t" has type "t" but an expression was expected of type
         "('a : value mod global)"
       The kind of t is immutable_data
         because of the definition of t at line 1, characters 0-32.
       But the kind of t must be a subkind of value mod global
         because of the definition of cross_global at line 9, characters 53-64.
|}]

type 'a t = { x : 'a }
let int = { x = 10 }
let func = { x = fun () -> () }
[%%expect.type {|
type 'a t = { x : 'a; }
val int : int t
val func : (unit -> unit) t
|}]

let () =
  cross_many int;
  cross_portable int;
  cross_contended int;
  cross_nonnull int

let () =
  cross_contended func;
  cross_nonnull func
(* CR layouts v2.8: fix in principal case. Internal ticket 5111 *)
[%%expect.principal {|
Line 2, characters 13-16:
2 |   cross_many int;
                 ^^^
Error: The value "int" has type "int t" but an expression was expected of type
         "('a : value mod many)"
       The kind of int t is immutable_data with int
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod many
         because of the definition of cross_many at line 13, characters 49-60.

Line 8, characters 18-22:
8 |   cross_contended func;
                      ^^^^
Error: The value "func" has type "(unit -> unit) t"
       but an expression was expected of type "('a : value mod contended)"
       The kind of (unit -> unit) t is immutable_data with unit -> unit
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod contended
         because of the definition of cross_contended at line 11, characters 59-70.
|}]

let () = cross_aliased int
[%%expect.error {|
Line 1, characters 23-26:
1 | let () = cross_aliased int
                           ^^^
Error: The value "int" has type "int t" but an expression was expected of type
         "('a : value mod aliased)"
       The kind of int t is immutable_data
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod aliased
         because of the definition of cross_aliased at line 10, characters 55-66.
|}]
[%%expect.principal {|
Line 1, characters 23-26:
1 | let () = cross_aliased int
                           ^^^
Error: The value "int" has type "int t" but an expression was expected of type
         "('a : value mod aliased)"
       The kind of int t is immutable_data with int
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod aliased
         because of the definition of cross_aliased at line 10, characters 55-66.
|}]

let () = cross_portable func
[%%expect.error {|
Line 1, characters 24-28:
1 | let () = cross_portable func
                            ^^^^
Error: The value "func" has type "(unit -> unit) t"
       but an expression was expected of type "('a : value mod portable)"
       The kind of (unit -> unit) t is value non_float mod immutable
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod portable
         because of the definition of cross_portable at line 12, characters 57-68.
|}]
[%%expect.principal {|
Line 1, characters 24-28:
1 | let () = cross_portable func
                            ^^^^
Error: The value "func" has type "(unit -> unit) t"
       but an expression was expected of type "('a : value mod portable)"
       The kind of (unit -> unit) t is immutable_data with unit -> unit
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod portable
         because of the definition of cross_portable at line 12, characters 57-68.
|}]

let () = cross_external func
[%%expect.error {|
Line 1, characters 24-28:
1 | let () = cross_external func
                            ^^^^
Error: The value "func" has type "(unit -> unit) t"
       but an expression was expected of type "('a : value mod external_)"
       The kind of (unit -> unit) t is value non_float mod immutable
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod external_
         because of the definition of cross_external at line 15, characters 58-69.
|}]
[%%expect.principal {|
Line 1, characters 24-28:
1 | let () = cross_external func
                            ^^^^
Error: The value "func" has type "(unit -> unit) t"
       but an expression was expected of type "('a : value mod external_)"
       The kind of (unit -> unit) t is immutable_data with unit -> unit
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod external_
         because of the definition of cross_external at line 15, characters 58-69.
|}]

type 'a t = { x : 'a }
type t_test = int t require_many
type t_test = int t require_portable
type t_test = int t require_contended
type t_test = (unit -> unit) t require_contended
type ('a : value mod contended) t_test = 'a t require_contended
type 'a t_test = 'a t require_nonnull
(* CR layouts v2.8: fix principal case. Internal ticket 5111 *)
[%%expect.principal {|
type 'a t = { x : 'a; }

Line 2, characters 14-19:
2 | type t_test = int t require_many
                  ^^^^^
Error: This type "int t" should be an instance of type "('a : value mod many)"
       The kind of int t is immutable_data with int
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod many
         because of the definition of require_many at line 21, characters 0-39.

Line 3, characters 14-19:
3 | type t_test = int t require_portable
                  ^^^^^
Error: This type "int t" should be an instance of type
         "('a : value mod portable)"
       The kind of int t is immutable_data with int
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod portable
         because of the definition of require_portable at line 20, characters 0-47.

Line 4, characters 14-19:
4 | type t_test = int t require_contended
                  ^^^^^
Error: This type "int t" should be an instance of type
         "('a : value mod contended)"
       The kind of int t is immutable_data with int
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod contended
         because of the definition of require_contended at line 19, characters 0-49.

Line 5, characters 14-30:
5 | type t_test = (unit -> unit) t require_contended
                  ^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) t" should be an instance of type
         "('a : value mod contended)"
       The kind of (unit -> unit) t is immutable_data with unit -> unit
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod contended
         because of the definition of require_contended at line 19, characters 0-49.

Line 6, characters 41-45:
6 | type ('a : value mod contended) t_test = 'a t require_contended
                                             ^^^^
Error: This type "'a t" should be an instance of type
         "('b : value mod contended)"
       The kind of 'a t is immutable_data with 'a
         because of the definition of t at line 1, characters 0-22.
       But the kind of 'a t must be a subkind of value mod contended
         because of the definition of require_contended at line 19, characters 0-49.

type 'a t_test = 'a t require_nonnull
|}]
[%%expect.type {|
type 'a t = { x : 'a; }
type t_test = int t require_many
type t_test = int t require_portable
type t_test = int t require_contended
type t_test = (unit -> unit) t require_contended
type ('a : value mod contended) t_test = 'a t require_contended
type 'a t_test = 'a t require_nonnull
|}]

type t_test = int t require_global
[%%expect.error {|
Line 1, characters 14-19:
1 | type t_test = int t require_global
                  ^^^^^
Error: This type "int t" should be an instance of type "('a : value mod global)"
       The kind of int t is immutable_data
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod global
         because of the definition of require_global at line 17, characters 0-43.
|}]
[%%expect.principal {|
Line 1, characters 14-19:
1 | type t_test = int t require_global
                  ^^^^^
Error: This type "int t" should be an instance of type "('a : value mod global)"
       The kind of int t is immutable_data with int
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod global
         because of the definition of require_global at line 17, characters 0-43.
|}]

type t_test = int t require_aliased
[%%expect.error {|
Line 1, characters 14-19:
1 | type t_test = int t require_aliased
                  ^^^^^
Error: This type "int t" should be an instance of type "('a : value mod aliased)"
       The kind of int t is immutable_data
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod aliased
         because of the definition of require_aliased at line 18, characters 0-45.
|}]
[%%expect.principal {|
Line 1, characters 14-19:
1 | type t_test = int t require_aliased
                  ^^^^^
Error: This type "int t" should be an instance of type "('a : value mod aliased)"
       The kind of int t is immutable_data with int
         because of the definition of t at line 1, characters 0-22.
       But the kind of int t must be a subkind of value mod aliased
         because of the definition of require_aliased at line 18, characters 0-45.
|}]

type t_test = (unit -> unit) t require_portable
[%%expect.error {|
Line 1, characters 14-30:
1 | type t_test = (unit -> unit) t require_portable
                  ^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) t" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) t is value non_float mod immutable
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod portable
         because of the definition of require_portable at line 20, characters 0-47.
|}]
[%%expect.principal {|
Line 1, characters 14-30:
1 | type t_test = (unit -> unit) t require_portable
                  ^^^^^^^^^^^^^^^^
Error: This type "(unit -> unit) t" should be an instance of type
         "('a : value mod portable)"
       The kind of (unit -> unit) t is immutable_data with unit -> unit
         because of the definition of t at line 1, characters 0-22.
       But the kind of (unit -> unit) t must be a subkind of
           value mod portable
         because of the definition of require_portable at line 20, characters 0-47.
|}]

type ('a : value mod contended) t_test = 'a t require_portable
[%%expect.error {|
Line 1, characters 41-45:
1 | type ('a : value mod contended) t_test = 'a t require_portable
                                             ^^^^
Error: This type "'a t" should be an instance of type "('b : value mod portable)"
       The kind of 'a t is immutable_data with 'a
         because of the definition of t at line 1, characters 0-22.
       But the kind of 'a t must be a subkind of value mod portable
         because of the definition of require_portable at line 20, characters 0-47.
|}]

type ('a : value mod external_) t_test = 'a t require_external
[%%expect.error {|
Line 1, characters 41-45:
1 | type ('a : value mod external_) t_test = 'a t require_external
                                             ^^^^
Error: This type "'a t" should be an instance of type
         "('b : value mod external_)"
       The kind of 'a t is immutable_data with 'a
         because of the definition of t at line 1, characters 0-22.
       But the kind of 'a t must be a subkind of value mod external_
         because of the definition of require_external at line 23, characters 0-48.
|}]

(**** Test 5: Module inclusion check ****)

module M : sig
  type t : immutable_data
end = struct
  type t = { x : int }
end
[%%expect.type {|
module M : sig type t : immutable_data end
|}]

module M : sig
  type t : mutable_data
end = struct
  type t = { mutable x : int; y : int }
end
[%%expect.type {|
module M : sig type t : mutable_data end
|}]

module M : sig
  type t : immutable_data
end = struct
  type t : mutable_data = { x : int }
end
[%%expect.type {|
module M : sig type t : immutable_data end
|}]

module M : sig
  type ('a : immutable_data) t : immutable_data
end = struct
  type ('a : immutable_data) t = { x : 'a }
end
[%%expect.type {|
module M : sig type ('a : immutable_data) t : immutable_data end
|}]

module M : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t = { x : 'a }
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a end
|}]

module M : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t = { x : 'a; y : int }
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a end
|}]

module M : sig
  type 'a t : immutable_data with int with 'a
end = struct
  type 'a t = { x : 'a; y : int }
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a end
|}]

module M : sig
  type t : mutable_data
end = struct
  type t = { x : int; y : string }
end
[%%expect.type {|
module M : sig type t : mutable_data end
|}]

module M : sig
  type t : immutable_data
end = struct
  type t = { mutable x : int; y : string }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { mutable x : int; y : string }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { mutable x : int; y : string; } end
       is not included in
         sig type t : immutable_data end
       Type declarations do not match:
         type t = { mutable x : int; y : string; }
       is not included in
         type t : immutable_data
       The kind of the first is mutable_data
         because of the definition of t at line 4, characters 2-42.
       But the kind of the first must be a subkind of immutable_data
         because of the definition of t at line 2, characters 2-25.
|}]

module M : sig
  type t : immutable_data
end = struct
  type t = { x : int ref; y : string }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { x : int ref; y : string }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { x : int ref; y : string; } end
       is not included in
         sig type t : immutable_data end
       Type declarations do not match:
         type t = { x : int ref; y : string; }
       is not included in
         type t : immutable_data
       The kind of the first is mutable_data
         because of the definition of t at line 4, characters 2-38.
       But the kind of the first must be a subkind of immutable_data
         because of the definition of t at line 2, characters 2-25.
|}]

module M : sig
  type 'a t : immutable_data
end = struct
  type 'a t = { x : 'a; y : string }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type 'a t = { x : 'a; y : string }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = { x : 'a; y : string; } end
       is not included in
         sig type 'a t : immutable_data end
       Type declarations do not match:
         type 'a t = { x : 'a; y : string; }
       is not included in
         type 'a t : immutable_data
       The kind of the first is immutable_data with 'a
         because of the definition of t at line 4, characters 2-36.
       But the kind of the first must be a subkind of immutable_data
         because of the definition of t at line 2, characters 2-28.
|}]

module M : sig
  type 'a t : immutable_data
end = struct
  type 'a t = { x : int; y : string }
end
[%%expect.type {|
module M : sig type 'a t : immutable_data end
|}]

(****************************************)

type ('a : immutable_data) t : immutable_data = { x : 'a list }
[%%expect.type {|
type ('a : immutable_data) t = { x : 'a list; }
|}]

type ('a : immutable_data) t : immutable_data = { x : 'a option }
type ('a : immutable_data) t : immutable_data = { x : 'a }
type ('a : immutable_data) t : immutable_data = 'a list
[%%expect.type {|
type ('a : immutable_data) t = { x : 'a option; }
type ('a : immutable_data) t = { x : 'a; }
type ('a : immutable_data) t = 'a list
|}]

(***************************************************)
(* Unboxed versions of records with mutable fields *)

type t = { mutable x : int; y : int }
[%%expect.type {|
type t = { mutable x : int; y : int; }
|}]

(* Unboxed records, mutable or not, aren't blocks, so they cross locality,
   uniqueness, and externality. *)
let f (x : t# @ local) : t# = x
let f (x : t# @ aliased) : t# @ unique = x
type k : (value mod external_) & (value mod external_) = t#
[%%expect.type {|
val f : t# @ local -> t#
val f : t# -> t# @ unique
type k = t#
|}]

(* Like mutable boxed records, they don't cross contention or visibility.
   These are the axes on which [mutable_data] and [immutable_data] differ. *)
let f (x : t# @ contended) : t# @ uncontended = x
[%%expect.error {|
Line 1, characters 48-49:
1 | let f (x : t# @ contended) : t# @ uncontended = x
                                                    ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let f (x : t# @ immutable) : t# @ read_write = x
[%%expect.error {|
Line 1, characters 47-48:
1 | let f (x : t# @ immutable) : t# @ read_write = x
                                                   ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

type k : immutable_data & immutable_data = t#
[%%expect.error {|
Line 1, characters 0-45:
1 | type k : immutable_data & immutable_data = t#
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t#" is
           mutable_data non_pointer mod global unforkable yielding
           & mutable_data non_pointer mod global unforkable yielding
         because it is an unboxed record.
       But the kind of type "t#" must be a subkind of
           immutable_data & immutable_data
         because of the definition of k at line 1, characters 0-45.
|}]

type int_ref = { mutable x : int }
let f (x : int_ref# @ contended) = use_uncontended x
[%%expect.error {|
Line 2, characters 51-52:
2 | let f (x : int_ref# @ contended) = use_uncontended x
                                                       ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
type int_ref = { mutable x : int; }
|}]

type wrapper = #{ inner : int_ref# }
let f (x : wrapper @ contended) = use_uncontended x
[%%expect.error {|
Line 2, characters 50-51:
2 | let f (x : wrapper @ contended) = use_uncontended x
                                                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
type wrapper = #{ inner : int_ref#; }
|}]

(* The modalities implied by [mutable] still apply *)
type t
type t_ref = { mutable c : t }
let implied_global_modality (x : t_ref# @ local) = use_global x
let no_implied_portable_modality (x : t_ref# @ nonportable) = use_portable x
[%%expect.error {|
Line 4, characters 75-76:
4 | let no_implied_portable_modality (x : t_ref# @ nonportable) = use_portable x
                                                                               ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
type t
type t_ref = { mutable c : t; }
val implied_global_modality : t_ref# @ local -> unit
|}]

(* A [contended] modality above a mutable label hides its mutability on
   contention... *)
type mut_inner = #{ mutable y : int }
type mod_outer = #{ x : mut_inner @@ contended }
let f (x : mod_outer @ contended) = use_uncontended x
[%%expect.type {|
type mut_inner = #{ mutable y : int; }
type mod_outer = #{ x : mut_inner @@ contended; }
val f : mod_outer @ contended -> unit
|}]

(* ...but not on visibility *)
let f (x : mod_outer @ immutable) : mod_outer @ read_write = x
[%%expect.error {|
Line 1, characters 61-62:
1 | let f (x : mod_outer @ immutable) : mod_outer @ read_write = x
                                                                 ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

(* A [shared] modality above a mutable label only partly hides its mutability:
   [shared_outer] crosses contention from [shared], but not from [contended] *)
type shared_outer = #{ s : mut_inner @@ shared }
let f (x : shared_outer @ shared) = use_uncontended x
[%%expect.type {|
type shared_outer = #{ s : mut_inner @@ shared; }
val f : shared_outer @ shared -> unit
|}]

let f (x : shared_outer @ contended) = use_uncontended x
[%%expect.error {|
Line 1, characters 55-56:
1 | let f (x : shared_outer @ contended) = use_uncontended x
                                                           ^
Error: This value is "corrupted" because it crosses with something
         which is "contended".
       However, the highlighted expression is expected to be "uncontended".
|}]

(* As a kind, it crosses contention only up to [shared] *)
let f (x : shared_outer) : (_ : value mod shared) = x
let f (x : shared_outer) : (_ : value mod contended) = x
[%%expect.error {|
Line 2, characters 55-56:
2 | let f (x : shared_outer) : (_ : value mod contended) = x
                                                           ^
Error: The value "x" has type "shared_outer"
       but an expression was expected of type "('a : value mod contended)"
       The kind of shared_outer is
           mutable_data non_pointer
             mod global shared dynamic unforkable yielding
         because of the definition of shared_outer at line 1, characters 0-48.
       But the kind of shared_outer must be a subkind of value mod contended
         because of the annotation on the wildcard _ at line 2, characters 27-52.
|}]
[%%expect.type {|
val f : shared_outer -> shared_outer
|}]

(* In contrast, a [contended] modality below a mutable label doesn't impact the
   wrapper's crossing *)
type mod_inner = #{ i : int @@ contended }
type mut_outer = #{ mutable u : mod_inner }
let f (x : mut_outer @ contended) = use_uncontended x
[%%expect.error {|
Line 3, characters 52-53:
3 | let f (x : mut_outer @ contended) = use_uncontended x
                                                        ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
type mod_inner = #{ i : int @@ contended; }
type mut_outer = #{ mutable u : mod_inner; }
|}]

(* Nor does one on the mutable label itself, since it applies only to the
   label's contents *)
type mut_mod = #{ mutable v : int @@ contended }
let f (x : mut_mod @ contended) = use_uncontended x
[%%expect.error {|
Line 2, characters 50-51:
2 | let f (x : mut_mod @ contended) = use_uncontended x
                                                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
type mut_mod = #{ mutable v : int @@ contended; }
|}]

(* With an [any] field, the declared kind is imprecise, so the kind of an
   instance is recomputed from its labels. This still accounts for mutable
   labels. (Under -principal, jkinds don't recompute here.) *)
type ('a : any) any_mut = #{ a : 'a; mutable m : int }
let crosses_locality (x : int any_mut @ local) : int any_mut @ global = x
let but_not_contention (x : int any_mut @ contended) : int any_mut @ uncontended = x
[%%expect.error {|
Line 3, characters 83-84:
3 | let but_not_contention (x : int any_mut @ contended) : int any_mut @ uncontended = x
                                                                                       ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.principal {|
type ('a : any) any_mut = #{ a : 'a; mutable m : int; }

Line 2, characters 72-73:
2 | let crosses_locality (x : int any_mut @ local) : int any_mut @ global = x
                                                                            ^
Error: This value is "local" to the parent region but is expected to be "global".

Line 3, characters 83-84:
3 | let but_not_contention (x : int any_mut @ contended) : int any_mut @ uncontended = x
                                                                                       ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
type ('a : any) any_mut = #{ a : 'a; mutable m : int; }
val crosses_locality : int any_mut @ local -> int any_mut
|}]

(* Single-label unboxed records are looked through when checking a kind, which
   can refine the declared layout. But no contents could make [ref_hash] cross
   contention, so a requirement to cross contention fails without checking the
   contents. *)
type 'a ref_hash = #{ mutable contents : 'a }
let f (x : int ref_hash) : (_ : value non_pointer) = x
[%%expect.type {|
type 'a ref_hash = #{ mutable contents : 'a; }
val f : int ref_hash -> int ref_hash
|}]

let f (x : int ref_hash) : (_ : immediate) = x
[%%expect.error {|
Line 1, characters 45-46:
1 | let f (x : int ref_hash) : (_ : immediate) = x
                                                 ^
Error: The value "x" has type "int ref_hash"
       but an expression was expected of type "('a : immediate)"
       The kind of int ref_hash is
           mutable_data non_pointer mod global dynamic unforkable yielding
         because of the definition of ref_hash at line 1, characters 0-45.
       But the kind of int ref_hash must be a subkind of immediate
         because of the annotation on the wildcard _ at line 1, characters 27-42.
|}]

(* The kind reported here is recomputed from the contents, so the failure
   reasons must be too. Under -principal, the per-axis explanation must not
   list portability, which [int port] crosses. *)
type 'a port = { x : 'a @@ portable }
let f (x : int port ref_hash) : (_ : immutable_data) = x
[%%expect.error {|
Line 2, characters 55-56:
2 | let f (x : int port ref_hash) : (_ : immutable_data) = x
                                                           ^
Error: The value "x" has type "int port ref_hash"
       but an expression was expected of type "('a : immutable_data)"
       The kind of int port ref_hash is
           mutable_data mod global dynamic unforkable yielding
         because of the definition of ref_hash at line 1, characters 0-45.
       But the kind of int port ref_hash must be a subkind of immutable_data
         because of the annotation on the wildcard _ at line 2, characters 32-52.
|}]
[%%expect.principal {|
type 'a port = { x : 'a @@ portable; }

Line 2, characters 55-56:
2 | let f (x : int port ref_hash) : (_ : immutable_data) = x
                                                           ^
Error: The value "x" has type "int port ref_hash"
       but an expression was expected of type "('a : immutable_data)"
       The kind of int port ref_hash is
           mutable_data
             mod global dynamic unforkable yielding
             with int @@ global many portable dynamic
         because of the definition of ref_hash at line 1, characters 0-45.
       But the kind of int port ref_hash must be a subkind of immutable_data
         because of the annotation on the wildcard _ at line 2, characters 32-52.

       The first mode-crosses less than the second along:
         contention: mod uncontended ≰ mod contended
         statefulness: mod stateless with int ≰ mod stateless
         visibility: mod read_write ≰ mod immutable
|}]
[%%expect.type {|
type 'a port = { x : 'a @@ portable; }
|}]

(* A mutable label contributes to the kind of an unboxed record declaration,
   so it can violate the declaration's kind annotation *)
type t : immutable_data = #{ mutable x : int }
[%%expect.error {|
Line 1, characters 0-46:
1 | type t : immutable_data = #{ mutable x : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is
           mutable_data non_pointer mod global dynamic unforkable yielding
         because it is an unboxed record.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
