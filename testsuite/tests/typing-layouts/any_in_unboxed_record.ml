(* TEST
 include stdlib_stable;
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

open Stdlib_stable

type ('a : any) t = { fst : 'a; mutable snd : 'a }
[%%expect.error {|
Line 1, characters 5-18:
1 | open Stdlib_stable
         ^^^^^^^^^^^^^
Error: Unbound module "Stdlib_stable"
|}]
[%%expect.type {|
type ('a : any) t = { fst : 'a; mutable snd : 'a; }
|}]

let fst t = t.#fst
[%%expect.type {|
val fst : 'a t# -> 'a
|}]

let fst (type a : any) (t : a t#) = t.#fst
[%%expect.error {|
Line 1, characters 23-33:
1 | let fst (type a : any) (t : a t#) = t.#fst
                           ^^^^^^^^^^
Error: This pattern matches values of type "a t#"
       but a pattern was expected which matches values of type
         "('a : '_representable_layout_1 & '_representable_layout_2)"
       The layout of a t# is any & any
         because it is an unboxed record.
       But the layout of a t# must be representable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
|}]

let fst (t : int t#) = t.#fst
[%%expect.type {|
val fst : int t# -> int
|}]

let fst (type a : value) (t : a t#) = t.#fst
[%%expect.type {|
val fst : 'a t# -> 'a
|}]

let fst (t : int64_u t#) = t.#fst
[%%expect.type {|
val fst : int64_u t# -> int64_u
|}]

let fst (t : int64_u t#) =
  match t with #{ fst; _ } -> fst
[%%expect.type {|
val fst : int64_u t# -> int64_u
|}]

let fst (type a : bits64) (t : a t#) = t.#fst
[%%expect.type {|
val fst : ('a : bits64). 'a t# -> 'a
|}]

let fst (type a : bits64) (t : a t#) =
  match t with #{ fst; _ } -> fst
[%%expect.type {|
val fst : ('a : bits64). 'a t# -> 'a
|}]

let make fst snd = #{ fst; snd }
[%%expect.type {|
val make : 'a -> ('a -> 'a t#) @ local
|}]

let make (fst : int) snd = #{ fst; snd }
[%%expect.type {|
val make : int -> (int -> int t#) @ local
|}]

let make (fst : int) (snd : int) = #{ fst; snd }
[%%expect.type {|
val make : int -> (int -> int t#) @ local
|}]

let make fst snd : int t# = #{ fst; snd }
[%%expect.type {|
val make : int -> (int -> int t#) @ local
|}]

let make (type a : value) (fst : a) (snd : a) = #{ fst; snd }
[%%expect.type {|
val make : 'a -> ('a -> 'a t#) @ local
|}]

let make (type a : value) fst snd : a t# = #{ fst; snd }
[%%expect.type {|
val make : 'a -> ('a -> 'a t#) @ local
|}]

let make (fst : int64_u) snd = #{ fst; snd }
[%%expect.type {|
val make : int64_u -> (int64_u -> int64_u t#) @ local
|}]

let make (fst : int64_u) (snd : int64_u) = #{ fst; snd }
[%%expect.type {|
val make : int64_u -> (int64_u -> int64_u t#) @ local
|}]

let make (type a : bits64) (fst : a) (snd : a) = #{ fst; snd }
[%%expect.type {|
val make : ('a : bits64). 'a -> 'a -> 'a t#
|}]

external box_int64 : int64_u -> int64 = "%box_int64"
[%%expect.type {|
external box_int64 : int64_u -> int64 = "%box_int64"
|}]

let[@inline never] make_test_value () = #{ fst = #1L; snd = #2L }
[%%expect.type {|
val make_test_value : unit -> int64_u t#
|}]

let test_direct =
  (* Check that projecting from a block with an [any] accounts for the layouts
     of all previous fields in the block *)
  (make_test_value ()).#snd |> box_int64
[%%expect.type {|
val test_direct : int64
|}]

let[@inline never] make_unboxed_pair_value () : #(int64_u * int64_u) t# =
  #{ fst = #(#1L, #2L); snd = #(#3L, #4L) }
[%%expect.type {|
val make_unboxed_pair_value : unit -> #(int64_u * int64_u) t#
|}]

let test_unboxed_pair_direct =
  let #(_fst, snd) = (make_unboxed_pair_value ()).#snd in snd |> box_int64
[%%expect.type {|
val test_unboxed_pair_direct : int64
|}]

let[@inline never] make_nested_value () : int64_u t# t# =
  #{ fst = #{ fst = #1L; snd = #2L }; snd = #{ fst = #3L; snd = #4L } }
[%%expect.type {|
val make_nested_value : unit -> int64_u t# t#
|}]

let test_nested_direct =
  (make_nested_value ()).#snd.#snd |> box_int64
[%%expect.type {|
val test_nested_direct : int64
|}]

(* Basic test of singleton case *)

type ('a : any) singleton = { singleton : 'a }

let test_singleton () = #{ singleton = 1 }

[%%expect.type {|
type ('a : any) singleton = { singleton : 'a; }
val test_singleton : unit -> int singleton#
|}]
