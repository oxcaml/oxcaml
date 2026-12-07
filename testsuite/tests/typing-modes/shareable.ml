(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

external ( ! ) : 'a ref @ shared -> 'a @@ portable = "%field0"

(* Closing over use of shared gives shareable *)

let foo () =
    let a = ref 0 in
    let bar () = !a in
    let _ @ shareable = bar in
    ()

let foo () =
  let a = ref 0 in
  let bar () = a := 1 in
  let _ @ shareable = bar in
  ()
[%%expect.error {|
Line 16, characters 22-25:
16 |   let _ @ shareable = bar in
                           ^^^
Error: This value is "nonportable"
         because it contains a usage (of the value "a" at line 15, characters 15-16)
         which is expected to be "uncontended".
       However, the highlighted expression is expected to be "shareable".
|}]

(* Closing over a shareable value also gives shareable. *)

let foo (f : (unit -> unit) @ shareable) @ shareable = fun () -> f ()

let foo (f : (unit -> unit) @ shareable) @ nonportable = fun () -> f ()

let foo (f : (unit -> unit) @ shareable) @ portable = fun () -> f ()
[%%expect.error {|
Line 5, characters 64-65:
5 | let foo (f : (unit -> unit) @ shareable) @ portable = fun () -> f ()
                                                                    ^
Error: The value "f" is "shareable"
       but is expected to be "portable"
         because it is used inside the function at line 5, characters 54-68
         which is expected to be "portable".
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

let foo (f : (unit -> unit) @ portable) @ shareable = fun () -> f ()

(* Modality. *)

type 'a t = { x : 'a @@ shareable }

let get : 'a t -> 'a @ shareable = fun t -> t.x

let get : 'a t -> 'a @ portable = fun t -> t.x
[%%expect.error {|
Line 9, characters 43-46:
9 | let get : 'a t -> 'a @ portable = fun t -> t.x
                                               ^^^
Error: This value is "shareable"
         because it is the field "x" of the record at line 9, characters 43-44
         which is "shareable" because it crosses with something
         which is "nonportable".
       However, the highlighted expression is expected to be "portable".
|}]

(* Crossing *)

type cross_shareable : value mod shareable

let cross_shareable1 (x : cross_shareable @ shareable) : _ @ portable = x
[%%expect.error {|
Line 3, characters 72-73:
3 | let cross_shareable1 (x : cross_shareable @ shareable) : _ @ portable = x
                                                                            ^
Error: This value is "shareable" but is expected to be "portable".
|}]

let cross_shareable2 (x : cross_shareable @ nonportable) : _ @ shareable = x

type t

type s : value mod shareable = { v : t @@ shareable } [@@unboxed]
type u : value mod corruptible = { v : t @@ corruptible } [@@unboxed]
[%%expect.error {|
Line 3, characters 0-6:
3 | type t
    ^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 5, characters 0-35:
5 | type 'a t = { x : 'a @@ shareable }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 7, characters 4-7:
7 | let get : 'a t -> 'a @ shareable = fun t -> t.x
        ^^^
  The value "get" has no valid type if "t/2" is shadowed.
|}]

let s_from_corruptible (x : s @ corruptible) : s @ portable = x

let s_from_nonportable (x : s @ nonportable) : s @ shareable = x

let s_no_self_cross (x : s @ shareable) : s @ portable = x
[%%expect.error {|
Line 5, characters 57-58:
5 | let s_no_self_cross (x : s @ shareable) : s @ portable = x
                                                             ^
Error: This value is "shareable"
       but is expected to be "corruptible" because it crosses with something
         which is expected to be "portable".
|}]

let u_from_shareable (x : u @ shareable) : u @ portable = x

let u_from_nonportable (x : u @ nonportable) : u @ corruptible = x

let u_no_self_cross (x : u @ corruptible) : u @ shareable = x
[%%expect.error {|
Line 5, characters 60-61:
5 | let u_no_self_cross (x : u @ corruptible) : u @ shareable = x
                                                                ^
Error: This value is "corruptible" but is expected to be "shareable".
|}]
