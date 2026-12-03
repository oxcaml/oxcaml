(* TEST
  flags += "-keywords 5.3";
  oxpect;
*)

(* From testsuite/tests/effect-syntax/modes.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

open Effect
[%%expect.type {|

|}]
open Effect.Deep
[%%expect.type {|

|}]

let use_unique : 'a @ unique -> unit = fun _ -> ()
[%%expect.type {|
val use_unique : 'a @ unique -> unit
|}]

let use_portable : 'a @ portable -> unit = fun _ -> ()
[%%expect.type {|
val use_portable : 'a @ portable -> unit
|}]

let use_portable_function : (unit -> unit) @ portable -> unit = fun _ -> ()
[%%expect.type {|
val use_portable_function : (unit -> unit) @ portable -> unit
|}]

let use_stateless : 'a @ stateless -> unit = fun _ -> ()
[%%expect.type {|
val use_stateless : 'a @ stateless -> unit
|}]

let use_contended : 'a @ contended -> unit = fun _ -> ()
[%%expect.type {|
val use_contended : 'a @ contended -> unit
|}]

let use_uncontended : 'a @ uncontended -> unit = fun _ -> ()
[%%expect.type {|
val use_uncontended : 'a -> unit
|}]

let use_immutable : 'a @ immutable -> unit = fun _ -> ()
[%%expect.type {|
val use_immutable : 'a @ immutable -> unit
|}]

let use_read_write : 'a @ read_write -> unit = fun _ -> ()
[%%expect.type {|
val use_read_write : 'a -> unit
|}]

type record = { a : int }
[%%expect.type {|
type record = { a : int; }
|}]

type _ eff += Need_ref : int ref eff
[%%expect.type {|
type _ eff += Need_ref : int ref eff
|}]

type _ eff += Need_unit : unit eff
[%%expect.type {|
type _ eff += Need_unit : unit eff
|}]

type _ eff += Payload : int ref -> unit eff
[%%expect.type {|
type _ eff += Payload : int ref -> unit eff
|}]

(* Can allocate local values inside a [match] body. *)
let match_body_internal_local () =
  match
    let (r @ local) = ref 0 in
    !r
  with
  | n -> n
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
File "_", line 6, characters 27-35:
Error: Unbound value continue
|}]
