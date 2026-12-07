(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

(*******************************)
(* Examples from documentation *)

(*************)
(* intro.md *)

type t = Con of { field : int list }

let free : t @ unique -> unit = fun t -> ()
let free_field (i @ unique) = ()
let store : t @ aliased -> unit = fun t -> ()
let store_field i = ()
let flip_coin () = true

let test () =
  let dup : t -> t * t @ aliased = function t -> t, t in
  let delay_free : t @ unique -> (unit -> unit) @ once = function t -> fun () -> free t in
  let alias : 'a @ unique -> 'a @ aliased = fun x -> x in
  let linearize : 'a @ many -> 'a @ once = fun x -> x in
  ()

type 'a aliased = { a : 'a @@ aliased } [@@unboxed]

let cons : 'a @ aliased -> 'a aliased list @ unique -> 'a aliased list @ unique =
  fun x xs -> { a = x } :: xs

type delayed_free = { id : int; callback : unit -> unit }

let get_id : delayed_free @ once -> int @ many = fun d -> d.id

type delayed_free = { ids : int list; callback : unit -> unit }

let get_ids : delayed_free @ once -> int list @ many = fun d -> d.ids
[%%expect.error {|
Line 33, characters 0-63:
33 | type delayed_free = { ids : int list; callback : unit -> unit }
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "delayed_free/2" by "delayed_free/1".
Line 29, characters 0-57:
29 | type delayed_free = { id : int; callback : unit -> unit }
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "delayed_free/2" came from this include.
Line 31, characters 4-10:
31 | let get_id : delayed_free @ once -> int @ many = fun d -> d.id
         ^^^^^^
  The value "get_id" has no valid type if "delayed_free/2" is shadowed.
|}]

let okay t =
  match t with
  | Con { field } -> free t

let bad t =
  match t with
  | Con { field } ->
    free_field field;
    free t
[%%expect.error {|
Line 9, characters 9-10:
9 |     free t
             ^
Error: This value is used here,
       but part of it has already been used as unique at:
Line 8, characters 15-20:
8 |     free_field field;
                   ^^^^^

|}]

let okay t =
  match t with
  | Con { field } ->
    if flip_coin ()
    then free_field field
    else free t

let okay t =
  match t with
  | Con { field } ->
    store_field field;
    store t

(****************)
(* pitfalls.md *)

let module_ret_unique =
  let mk () = Con { field = [1] } in
  let use () = free (mk ()) in
  ()

module Mk = struct
  let mk () = Con { field = [1] }
end

let module_ret_unique =
  let use () = free (Mk.mk ()) in
  ()

module Unique_array = struct
  let set : 'a @ unique -> int -> 'b -> 'a @ unique = fun arr -> fun i -> fun x -> arr
  let size arr = 10
end

let set_all_zero arr =
  for i = 0 to Unique_array.size arr do
    Unique_array.set arr i 0
  done
[%%expect.error {|
Line 37, characters 21-24:
37 |     Unique_array.set arr i 0
                          ^^^
Error: This value is "aliased"
         because it is used in a loop (at lines 36-38, characters 2-6).
       However, the highlighted expression is expected to be "unique".
|}]

let set_all_zero arr =
  let set = Unique_array.set arr in
  for i = 0 to Unique_array.size arr do
    set i 0
  done
[%%expect.error {|
Line 4, characters 4-7:
4 |     set i 0
        ^^^
Error: The value "set" is "once"
       but is expected to be "many"
         because it is used in a loop (at lines 3-5, characters 2-6).
|}]

let set_all_zero arr =
  let size (arr @ unique) = 10, arr in
  let rec loop idx arr =
    if idx == 0 then arr
    else loop (idx - 1) (Unique_array.set arr idx 0)
  in
  let size, arr = size arr in
  loop size arr

(****************)
(* reference.md *)

type t = { field1 : t; field2 : t }

let free : t @ unique -> unit = fun t -> ()
let free_field (i @ unique) = ()
let store : t @ aliased -> unit = fun t -> ()
let store_field i = ()
let flip_coin () = true

let okay t =
  if flip_coin ()
  then free t
  else (store t; store t)

let okay r =
  free r.field1;
  match r with
  | { field2; _ } -> free field2

let bad r =
  free r.field1;
  match r with
  | { field2; _ } -> free r
[%%expect.error {|
Line 34, characters 26-27:
34 |   | { field2; _ } -> free r
                               ^
Error: This value is used here,
       but part of it has already been used as unique at:
Line 32, characters 7-15:
32 |   free r.field1;
            ^^^^^^^^

|}]

let okay r =
  let x = r in
  free x.field1;
  match r with
  | { field2; _ } -> free field2

let id : 'a @ unique -> 'a @ unique = fun t -> t

let bad r =
  let x = id r in
  free x.field1;
  match r with
  | { field2; _ } -> free field2
[%%expect.error {|
Line 13, characters 4-17:
13 |   | { field2; _ } -> free field2
         ^^^^^^^^^^^^^
Error: This value is read from here,
       but it has already been used as unique at:
Line 10, characters 13-14:
10 |   let x = id r in
                  ^

|}]

let bad r =
  let x = { field1 = r.field1; field2 = r.field2 } in
  free x.field1;
  match r with
  | { field2; _ } -> free field2
[%%expect.error {|
Line 5, characters 26-32:
5 |   | { field2; _ } -> free field2
                              ^^^^^^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 40-48:
2 |   let x = { field1 = r.field1; field2 = r.field2 } in
                                            ^^^^^^^^

|}]

let check_tuple x y z =
  let m =
    match x, y, z with
    | p, q, r -> free p
  in m, y, y

let okay x y z =
  match x, y, z with
  | p, q, r -> free x.field1; free p.field2

let bad x y z =
  match x, y, z with
  | p, q, r as t -> free x.field1; free p.field2
[%%expect.error {|
Line 13, characters 25-26:
13 |   | p, q, r as t -> free x.field1; free p.field2
                              ^
Error: This value is read from here,
       but it has already been used as unique at:
Line 12, characters 8-9:
12 |   match x, y, z with
             ^

|}]
