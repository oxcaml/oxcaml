(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

external ( ! ) : 'a ref @ shared -> 'a @@ portable = "%field0"

[%%expect.type {|
external ( ! ) : 'a ref @ shared -> 'a = "%field0"
|}]

(* Closing over use of shared gives shareable *)

let foo () =
    let a = ref 0 in
    let bar () = !a in
    let _ @ shareable = bar in
    ()
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
  let a = ref 0 in
  let bar () = a := 1 in
  let _ @ shareable = bar in
  ()

[%%expect.error {|
Line 4, characters 22-25:
4 |   let _ @ shareable = bar in
                          ^^^
Error: This value is "nonportable"
         because it contains a usage (of the value "a" at line 3, characters 15-16)
         which is expected to be "uncontended".
       However, the highlighted expression is expected to be "shareable".
|}]
[%%expect.type {|
|}]

(* Closing over a shareable value also gives shareable. *)

let foo (f : (unit -> unit) @ shareable) @ shareable = fun () -> f ()
[%%expect.type {|
val foo : (unit -> unit) @ shareable -> (unit -> unit) @ shareable
|}]

let foo (f : (unit -> unit) @ shareable) @ nonportable = fun () -> f ()
[%%expect.type {|
val foo : (unit -> unit) @ shareable -> unit -> unit
|}]

let foo (f : (unit -> unit) @ shareable) @ portable = fun () -> f ()
[%%expect.error {|
Line 1, characters 64-65:
1 | let foo (f : (unit -> unit) @ shareable) @ portable = fun () -> f ()
                                                                    ^
Error: The value "f" is "shareable"
       but is expected to be "portable"
         because it is used inside the function at line 1, characters 54-68
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

let foo (f : (unit -> unit) @ nonportable) @ shareable = fun () -> f ()
[%%expect.error {|
Line 1, characters 67-68:
1 | let foo (f : (unit -> unit) @ nonportable) @ shareable = fun () -> f ()
                                                                       ^
Error: The value "f" is "nonportable"
       but is expected to be "shareable"
         because it is used inside the function at line 1, characters 57-71
         which is expected to be "shareable".
|}]
[%%expect.type {|
|}]

let foo (f : (unit -> unit) @ portable) @ shareable = fun () -> f ()
[%%expect.type {|
val foo : (unit -> unit) @ portable -> (unit -> unit) @ shareable
|}]

(* Modality. *)

type 'a t = { x : 'a @@ shareable }

let get : 'a t -> 'a @ shareable = fun t -> t.x

[%%expect.type {|
type 'a t = { x : 'a @@ shareable; }
val get : 'a t -> 'a @ shareable
|}]

let get : 'a t -> 'a @ portable = fun t -> t.x

[%%expect.error {|
Line 1, characters 43-46:
1 | let get : 'a t -> 'a @ portable = fun t -> t.x
                                               ^^^
Error: This value is "shareable"
         because it is the field "x" of the record at line 1, characters 43-44
         which is "shareable" because it crosses with something
         which is "nonportable".
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* Crossing *)

type cross_shareable : value mod shareable

[%%expect.type {|
type cross_shareable : value mod shareable
|}]

let cross_shareable1 (x : cross_shareable @ shareable) : _ @ portable = x

[%%expect.error {|
Line 1, characters 72-73:
1 | let cross_shareable1 (x : cross_shareable @ shareable) : _ @ portable = x
                                                                            ^
Error: This value is "shareable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let cross_shareable2 (x : cross_shareable @ nonportable) : _ @ shareable = x

[%%expect.type {|
val cross_shareable2 : cross_shareable -> cross_shareable @ shareable
|}]

type t'

type s : value mod shareable = { v : t' @@ shareable } [@@unboxed]
type u : value mod corruptible = { v : t' @@ corruptible } [@@unboxed]

[%%expect.error {|
|}]
[%%expect.type {|
type t'
type s = { v : t' @@ shareable; } [@@unboxed]
type u = { v : t' @@ corruptible; } [@@unboxed]
|}]

let s_from_corruptible (x : s @ corruptible) : s @ portable = x

let s_from_nonportable (x : s @ nonportable) : s @ shareable = x

[%%expect.type {|
val s_from_corruptible : s @ corruptible -> s @ portable
val s_from_nonportable : s -> s @ shareable
|}]

let s_no_self_cross (x : s @ shareable) : s @ portable = x

[%%expect.error {|
Line 1, characters 57-58:
1 | let s_no_self_cross (x : s @ shareable) : s @ portable = x
                                                             ^
Error: This value is "shareable"
       but is expected to be "corruptible" because it crosses with something
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

let u_from_shareable (x : u @ shareable) : u @ portable = x

let u_from_nonportable (x : u @ nonportable) : u @ corruptible = x

[%%expect.type {|
val u_from_shareable : u @ shareable -> u @ portable
val u_from_nonportable : u -> u @ corruptible
|}]

let u_no_self_cross (x : u @ corruptible) : u @ shareable = x

[%%expect.error {|
Line 1, characters 60-61:
1 | let u_no_self_cross (x : u @ corruptible) : u @ shareable = x
                                                                ^
Error: This value is "corruptible" but is expected to be "shareable".
|}]
[%%expect.type {|
|}]
