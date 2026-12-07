(* TEST
    oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let use_global : 'a @ global -> unit = fun _ -> ()
let use_unique : 'a @ unique -> unit = fun _ -> ()
let use_uncontended : 'a @ uncontended -> unit = fun _ -> ()
let use_uncontended_vv : ('a : value & value) @ uncontended -> unit = fun _ -> ()
let use_portable : 'a @ portable -> unit = fun _ -> ()
let use_portable_vv : ('a : value & value) @ portable -> unit = fun _ -> ()
let use_many : 'a @ many -> unit = fun _ -> ()
type ('a : value mod contended) require_contended
type ('a : value mod portable) require_portable
[%%expect.type {|
|}]

type 'a portable : value mod portable = { portable : 'a @@ portable } [@@unboxed]
type 'a portable_vv : value & value mod portable = { portable : ('a : value & value) @@ portable } [@@unboxed]
type 'a contended : value mod contended = { contended : 'a @@ contended } [@@unboxed]
type 'a contended_vv : value & value mod contended = { contended : ('a : value & value) @@ contended } [@@unboxed]
type 'a portended : value mod portable contended = { portended : 'a @@ portable contended } [@@unboxed]
type 'a portended_vv : value & value mod portable contended = { portended : ('a : value & value) @@ portable contended } [@@unboxed]
[%%expect.type {|
|}]

(* Unboxed records with modalities should cross regardless of what we put in them *)
let foo (x : (int -> int) portable @ nonportable) = use_portable x
let foo (x : (int -> int) ref portable @ nonportable) = use_portable x
let foo (x : int ref contended @ contended) = use_uncontended x
let foo (x : (int -> int) ref contended @ contended) = use_uncontended x
let foo (x : (int -> int) ref portended @ nonportable) =
  use_uncontended x;
  use_portable x
let foo (x : (int -> int) ref ref portended @ nonportable) =
  use_uncontended x;
  use_portable x
type test = (int -> int) portable require_portable
type test = (int -> int) ref portable require_portable
type test = int ref contended require_contended
type test = (int -> int) ref contended require_contended
type test = (int -> int) ref portended require_contended
type test = (int -> int) ref portended require_portable
type test = (int -> int) ref ref portended require_contended
type test = (int -> int) ref ref portended require_portable
[%%expect.type {|
|}]

(* Modalities should propagate through arbitrary levels of nesting *)
let foo (x : ((int -> int) portable portable portable) @ nonportable) = use_portable x
let foo (x : ((int -> int) portable ref portable ref portable) @ nonportable) = use_portable x
let foo (x : (((int -> int) ref) portable contended portable contended) @ nonportable contended) =
  use_uncontended x;
  use_portable x

type test = ((int -> int) portable portable portable) require_portable
type test = ((int -> int) portable ref portable ref portable) require_portable
type test = (((int -> int) ref) portable contended portable contended) require_portable
type test = (((int -> int) ref) portable contended portable contended) require_contended
[%%expect.type {|
|}]

(* Modalities should work in unboxed tuples and products too *)
let foo (x : #(int ref contended * int ref contended) @ contended) = use_uncontended_vv x
let foo (x : #(int ref * int ref) contended_vv @ contended) = use_uncontended_vv x
let foo (x : #(int ref contended * int ref contended) contended_vv @ contended) = use_uncontended_vv x
let foo (x : #((int -> int) ref portended * (int -> int) ref portended) @ nonportable contended) =
  use_portable_vv x;
  use_uncontended_vv x
let foo (x : #((int -> int) portable * int ref contended) portended_vv @ contended) =
  use_portable_vv x;
  use_uncontended_vv x
[%%expect.type {|
|}]

(* [@@unboxed] variants, of all sorts *)
type 'a portable = Portable of 'a @@ portable [@@unboxed]
let foo (x : (int -> int) portable @ nonportable) = use_portable x
[%%expect.type {|
|}]

let foo (x : int ref portable @ contended) = use_uncontended x
[%%expect.error {|
Line 1, characters 61-62:
1 | let foo (x : int ref portable @ contended) = use_uncontended x
                                                                 ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

type 'a portable = Portable of { portable : 'a @@ portable } [@@unboxed]
let foo (x : (int -> int) portable @ nonportable) = use_portable x
[%%expect.type {|
|}]

let foo (x : int ref portable @ contended) = use_uncontended x
[%%expect.error {|
Line 1, characters 61-62:
1 | let foo (x : int ref portable @ contended) = use_uncontended x
                                                                 ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

type 'a portable = Portable : 'a @@ portable -> 'a portable [@@unboxed]
let foo (x : (int -> int) portable @ nonportable) = use_portable x
[%%expect.type {|
|}]

let foo (x : int ref portable @ contended) = use_uncontended x
[%%expect.error {|
Line 1, characters 61-62:
1 | let foo (x : int ref portable @ contended) = use_uncontended x
                                                                 ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

type 'a portable = Portable : { portable : 'a @@ portable } -> 'a portable [@@unboxed]
let foo (x : (int -> int) portable @ nonportable) = use_portable x
[%%expect.type {|
|}]

let foo (x : int ref portable @ contended) = use_uncontended x
[%%expect.error {|
Line 1, characters 61-62:
1 | let foo (x : int ref portable @ contended) = use_uncontended x
                                                                 ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

(* unboxed records *)

type 'a t : value & value mod portable =
  #{ x : 'a @@ portable; y : 'a @@ portable }
[%%expect.type {|
|}]

let f (x : (int -> int) t @ nonportable) = use_portable_vv x

[%%expect.type {|
|}]
(* CR layouts v2.8: fix principality. Internal ticket 5111 *)

type ('a : value & value mod portable) require_portable_vv

[%%expect.type {|
|}]

type t2 = (int -> int) t require_portable_vv

[%%expect.type {|
|}]
(* CR layouts v2.8: fix principality. Internal ticket 5111 *)

type 'a t : value & value mod portable =
  #{ x : 'a portable; y : 'a @@ portable }
[%%expect.error {|
Lines 1-2, characters 0-42:
1 | type 'a t : value & value mod portable =
2 |   #{ x : 'a portable; y : 'a @@ portable }
Error: Illegal shadowing of included type "t/2" by "t/3".
Lines 1-2, characters 0-45:
1 | type 'a t : value & value mod portable =
2 |   #{ x : 'a @@ portable; y : 'a @@ portable }
  Type "t/2" came from this include.
Line 1, characters 4-5:
1 | let f (x : (int -> int) t @ nonportable) = use_portable_vv x
        ^
  The value "f" has no valid type if "t/2" is shadowed.
|}]
[%%expect.type {|
|}]

type 'a t : value & value mod portable =
  #{ x : 'a portable; y : 'a portable }

[%%expect.type {|
|}]

type 'a t : value & value mod portable =
  #{ x : 'a contended; y : 'a @@ portable }

(* CR layouts: The formatting on this error message should be fixed. *)

[%%expect.error {|
Lines 1-2, characters 0-43:
1 | type 'a t : value & value mod portable =
2 |   #{ x : 'a contended; y : 'a @@ portable }
Error: This type definition does not satisfy its kind annotation
         value mod portable & value mod portable,
       because 'a is not mod portable.
|}]
[%%expect.type {|
|}]

type 'a t : value & value mod portable =
  #{ x : 'a contended; y : 'a portable }

[%%expect.error {|
Lines 1-2, characters 0-40:
1 | type 'a t : value & value mod portable =
2 |   #{ x : 'a contended; y : 'a portable }
Error: This type definition does not satisfy its kind annotation
         value mod portable & value mod portable,
       because 'a is not mod portable.
|}]
[%%expect.type {|
|}]
