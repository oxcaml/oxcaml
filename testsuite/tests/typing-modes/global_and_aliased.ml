(* TEST
   flags = "-w -220";
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* In this file, we test that [@@ global] always implies [@@ aliased]. *)

(* Types. *)

type 'a t1 : value mod global = { x1 : 'a @@ global } [@@unboxed]
type 'a t2 : value mod aliased = { x2 : 'a @@ aliased } [@@unboxed]
type 'a t3 : value mod global = { x3 : 'a @@ global aliased } [@@unboxed]
[%%expect.type {|
type 'a t1 = { x1 : 'a @@ global; } [@@unboxed]
type 'a t2 = { x2 : 'a @@ aliased; } [@@unboxed]
type 'a t3 = { x3 : 'a @@ global; } [@@unboxed]
|}]

type 'a t4 : value mod global = { x4 : 'a @@ global unique } [@@unboxed]

[%%expect.error {|
Line 1, characters 45-58:
1 | type 'a t4 : value mod global = { x4 : 'a @@ global unique } [@@unboxed]
                                                 ^^^^^^^^^^^^^
Error: The modality "global" can't be used together with "unique"
|}]
[%%expect.type {|
|}]

type t5 : value mod global unique = int

[%%expect.error {|
Line 1, characters 20-33:
1 | type t5 : value mod global unique = int
                        ^^^^^^^^^^^^^
Error: The modifier "global" can't be used together with "unique"
|}]
[%%expect.type {|
|}]

(* Constructors. *)

let mk1 (x1 : 'a) : 'a t1 @ unique = { x1 }
let mk2 (x2 : 'a @ local) : 'a t2 @ local unique = { x2 }
let mk3 (x3 : 'a) : 'a t3 @ unique = { x3 }

[%%expect.type {|
val mk1 : 'a -> 'a t1 @ unique
val mk2 : 'a @ local -> 'a t2 @ local unique
val mk3 : 'a -> 'a t3 @ unique
|}]

let fail1 (x1 : 'a @ local) : 'a t1 = { x1 }

[%%expect.error {|
Line 1, characters 40-42:
1 | let fail1 (x1 : 'a @ local) : 'a t1 = { x1 }
                                            ^^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is the field "x1" (with some modality) of the record at line 1, characters 38-44.
|}]
[%%expect.type {|
|}]

let fail3 (x3 : 'a @ local) : 'a t3 = { x3 }

[%%expect.error {|
Line 1, characters 40-42:
1 | let fail3 (x3 : 'a @ local) : 'a t3 = { x3 }
                                            ^^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is the field "x3" (with some modality) of the record at line 1, characters 38-44.
|}]
[%%expect.type {|
|}]


(* Destructors. *)

let unmk1 ({ x1 } : 'a t1 @ local) : 'a = x1
let unmk2 ({ x2 } : 'a t2 @ local) : 'a @ local = x2
let unmk3 ({ x3 } : 'a t3 @ local) : 'a = x3

[%%expect.type {|
val unmk1 : 'a t1 @ local -> 'a
val unmk2 : 'a t2 @ local -> 'a @ local
val unmk3 : 'a t3 @ local -> 'a
|}]

let fail1 ({ x1 } : 'a t1 @ local unique) : 'a @ unique = x1

[%%expect.error {|
Line 1, characters 58-60:
1 | let fail1 ({ x1 } : 'a t1 @ local unique) : 'a @ unique = x1
                                                              ^^
Error: This value is "aliased"
         because it is the field "x1" (with some modality) of the record at line 1, characters 11-17.
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.type {|
|}]

let fail2 ({ x2 } : 'a t2 @ local unique) : 'a @ unique = x2

[%%expect.error {|
Line 1, characters 58-60:
1 | let fail2 ({ x2 } : 'a t2 @ local unique) : 'a @ unique = x2
                                                              ^^
Error: This value is "aliased"
         because it is the field "x2" (with some modality) of the record at line 1, characters 11-17.
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.type {|
|}]

let fail3 ({ x3 } : 'a t3 @ local unique) : 'a @ unique = x3

[%%expect.error {|
Line 1, characters 58-60:
1 | let fail3 ({ x3 } : 'a t3 @ local unique) : 'a @ unique = x3
                                                              ^^
Error: This value is "aliased"
         because it is the field "x3" (with some modality) of the record at line 1, characters 11-17.
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.type {|
|}]

(* Mutable fields. *)

type 'a mut1 = { mutable x1 : 'a }
type 'a mut2 = { mutable x2 : 'a @@ global }
type 'a mut3 = { mutable x3 : 'a @@ local }
type 'a mut4 = { mutable x4 : 'a @@ aliased }
type 'a mut5 = { mutable x5 : 'a @@ local unique }

[%%expect.type {|
type 'a mut1 = { mutable x1 : 'a; }
type 'a mut2 = { mutable x2 : 'a; }
type 'a mut3 = { mutable x3 : 'a @@ local; }
type 'a mut4 = { mutable x4 : 'a; }
type 'a mut5 = { mutable x5 : 'a @@ local unique; }
|}]

(* CR modes: better error for implicit [@@ global]? *)
type 'a mut6 = { mutable x6 : 'a @@ unique }

[%%expect.error {|
Line 1, characters 36-42:
1 | type 'a mut6 = { mutable x6 : 'a @@ unique }
                                        ^^^^^^
Error: The modality "global" can't be used together with "unique"
|}]
[%%expect.type {|
|}]

(* [mod global] implies [mod aliased]. *)

type ('a : value mod global) u_global

type ('a : value mod aliased) u_aliased

type w_aliased : value mod aliased

type w_global : value mod global

[%%expect.type {|
type ('a : value mod global) u_global
type ('a : value mod aliased) u_aliased
type w_aliased : value mod aliased
type w_global : value mod global
|}]

type _fail = w_aliased u_global

[%%expect.error {|
Line 1, characters 13-22:
1 | type _fail = w_aliased u_global
                 ^^^^^^^^^
Error: This type "w_aliased" should be an instance of type
         "('a : value mod global)"
       The kind of w_aliased is value mod aliased
         because of the definition of w_aliased at line 5, characters 0-34.
       But the kind of w_aliased must be a subkind of value mod global
         because of the definition of u_global at line 1, characters 0-37.
|}]
[%%expect.type {|
|}]

type _z2 = w_global u_global

[%%expect.type {|
type _z2 = w_global u_global
|}]

type _z3 = w_aliased u_aliased

[%%expect.type {|
type _z3 = w_aliased u_aliased
|}]

type _z4 = w_global u_aliased

[%%expect.type {|
type _z4 = w_global u_aliased
|}]

(* val with @@ global unique errors *)
module type S = sig
    val foo : 'a -> 'a @@ global unique
end
[%%expect.error {|
Line 2, characters 26-39:
2 |     val foo : 'a -> 'a @@ global unique
                              ^^^^^^^^^^^^^
Error: The modality "global" can't be used together with "unique"
|}]
[%%expect.type {|
|}]

(* default @@ global, val @@ unique errors *)
module type S = sig @@ global
    val foo : 'a -> 'a @@ unique
end
[%%expect.error {|
Line 2, characters 26-32:
2 |     val foo : 'a -> 'a @@ unique
                              ^^^^^^
Error: The modality "global" can't be used together with "unique"
|}]
[%%expect.type {|
|}]

(* default @@ global unique errors *)
module type S = sig @@ global unique
    val foo : 'a -> 'a
end
[%%expect.error {|
Line 1, characters 23-36:
1 | module type S = sig @@ global unique
                           ^^^^^^^^^^^^^
Error: The modality "global" can't be used together with "unique"
|}]
[%%expect.type {|
|}]
