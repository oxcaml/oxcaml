(* TEST
   flags = "-w -220";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

(** In this file, we test the dual relationship between [visibility] and [statefulness]
    axes, [visibility] requirements over mutable record fields, and the kind [sync_data]. *)

(* CR nmatschke: It seems the below claim about which mode errors are printed
   first is no longer true. We could remove some portability and contention
   annotations from this file. *)

(* Visibility requirements over mutable record fields.
   [uncontended] to avoid contention errors printed first. *)

type 'a myref = { mutable a : 'a; b : 'a }

type middle_payload
type s : value mod read = { v : middle_payload @@ read } [@@unboxed]
type t : value mod write = { v : middle_payload @@ write } [@@unboxed]
type u : value mod reading = { v : middle_payload @@ reading } [@@unboxed]
type v : value mod writing = { v : middle_payload @@ writing } [@@unboxed]
type s_arrow : value mod read = { f : (int -> int) @@ read } [@@unboxed]
type t_arrow : value mod write = { f : (int -> int) @@ write } [@@unboxed]

let read_from_read (x : s @ read) : s @ read_write = x

let read_from_immutable (x : s @ immutable) : s @ write = x

let read_no_cross (x : s @ immutable) : s @ read = x
[%%expect.error {|
Line 27, characters 51-52:
27 | let read_no_cross (x : s @ immutable) : s @ read = x
                                                        ^
Error: This value is "write" because it crosses with something
         which is "immutable".
       However, the highlighted expression is expected to be "read" or "read_write".
|}]

let write_from_write (x : t @ write) : t @ read_write = x

let write_from_immutable (x : t @ immutable) : t @ read = x

let write_no_cross (x : t @ immutable) : t @ write = x
[%%expect.error {|
Line 5, characters 53-54:
5 | let write_no_cross (x : t @ immutable) : t @ write = x
                                                         ^
Error: This value is "read" because it crosses with something
         which is "immutable".
       However, the highlighted expression is expected to be "write" or "read_write".
|}]

let reading_from_writing (x : u @ writing) : u @ stateless = x

let reading_from_stateful (x : u @ stateful) : u @ reading = x

let reading_no_cross (x : u @ reading) : u @ stateless = x
[%%expect.error {|
Line 5, characters 57-58:
5 | let reading_no_cross (x : u @ reading) : u @ stateless = x
                                                             ^
Error: This value is "reading"
       but is expected to be "writing" because it crosses with something
         which is expected to be "stateless".
|}]

let writing_from_reading (x : v @ reading) : v @ stateless = x

let writing_from_stateful (x : v @ stateful) : v @ writing = x

let writing_no_cross (x : v @ writing) : v @ reading = x
[%%expect.error {|
Line 5, characters 55-56:
5 | let writing_no_cross (x : v @ writing) : v @ reading = x
                                                           ^
Error: This value is "writing" but is expected to be "reading".
|}]

let foo x a = x.a <- a

let foo (x @ read uncontended) a = x.a <- a
[%%expect.error {|
Line 3, characters 35-36:
3 | let foo (x @ read uncontended) a = x.a <- a
                                       ^
Error: This value is "read"
       but is expected to be "write" or "read_write"
         because its mutable field "a" is being written.
|}]

let foo (x @ write uncontended) a = x.a <- a

let foo (x @ immutable uncontended) a = x.a <- a
[%%expect.error {|
Line 3, characters 40-41:
3 | let foo (x @ immutable uncontended) a = x.a <- a
                                            ^
Error: This value is "immutable"
       but is expected to be "write" or "read_write"
         because its mutable field "a" is being written.
|}]

let foo (x @ read uncontended) = x.a

let foo (x @ write uncontended) = x.a
[%%expect.error {|
Line 3, characters 34-35:
3 | let foo (x @ write uncontended) = x.a
                                      ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

let foo (x @ immutable uncontended) = x.a
[%%expect.error {|
Line 1, characters 38-39:
1 | let foo (x @ immutable uncontended) = x.a
                                          ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

let foo (x @ read uncontended) upd = { x with a = upd }

let foo (x @ write uncontended) upd = { x with a = upd }

let foo (x @ immutable uncontended) upd = { x with a = upd }

let foo (x @ write uncontended) upd = { x with b = upd }
[%%expect.error {|
Line 7, characters 40-41:
7 | let foo (x @ write uncontended) upd = { x with b = upd }
                                            ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

let foo (x @ immutable uncontended) upd = { x with b = upd }
[%%expect.error {|
Line 1, characters 44-45:
1 | let foo (x @ immutable uncontended) upd = { x with b = upd }
                                                ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

(* Errors when mutating a record field print visibility before contention errors *)

let foo (x @ read contended) a = x.a <- a
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (x @ read contended) a = x.a <- a
                                     ^
Error: This value is "read"
       but is expected to be "write" or "read_write"
         because its mutable field "a" is being written.
|}]

let foo (x @ contended read) a = x.a <- a
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (x @ contended read) a = x.a <- a
                                     ^
Error: This value is "read"
       but is expected to be "write" or "read_write"
         because its mutable field "a" is being written.
|}]

let foo (x @ read shared) a = x.a <- a
[%%expect.error {|
Line 1, characters 30-31:
1 | let foo (x @ read shared) a = x.a <- a
                                  ^
Error: This value is "read"
       but is expected to be "write" or "read_write"
         because its mutable field "a" is being written.
|}]

let foo (x @ immutable contended) a = x.a
[%%expect.error {|
Line 1, characters 38-39:
1 | let foo (x @ immutable contended) a = x.a
                                          ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

(* Errors when reading a record field print visibility before contention errors *)

let foo (x @ write contended) = x.a
[%%expect.error {|
Line 1, characters 32-33:
1 | let foo (x @ write contended) = x.a
                                    ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

let foo (x @ contended write) = x.a
[%%expect.error {|
Line 1, characters 32-33:
1 | let foo (x @ contended write) = x.a
                                    ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

let foo (x @ write corrupted) = x.a
[%%expect.error {|
Line 1, characters 32-33:
1 | let foo (x @ write corrupted) = x.a
                                    ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

let foo (x @ immutable contended) = x.a
[%%expect.error {|
Line 1, characters 36-37:
1 | let foo (x @ immutable contended) = x.a
                                        ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "a" is being read.
|}]

(* visibility requirements over refs *)

let foo (x @ immutable) = x.contents
[%%expect.error {|
Line 1, characters 26-27:
1 | let foo (x @ immutable) = x.contents
                              ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ immutable shared) = x.contents
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (x @ immutable shared) = x.contents
                                     ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ immutable corrupted) = x.contents
[%%expect.error {|
Line 1, characters 36-37:
1 | let foo (x @ immutable corrupted) = x.contents
                                        ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ immutable uncontended) = x.contents
[%%expect.error {|
Line 1, characters 38-39:
1 | let foo (x @ immutable uncontended) = x.contents
                                          ^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ write) = x.contents
[%%expect.error {|
Line 1, characters 22-23:
1 | let foo (x @ write) = x.contents
                          ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ write shared) = x.contents
[%%expect.error {|
Line 1, characters 29-30:
1 | let foo (x @ write shared) = x.contents
                                 ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ write corrupted) = x.contents
[%%expect.error {|
Line 1, characters 32-33:
1 | let foo (x @ write corrupted) = x.contents
                                    ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ write uncontended) = x.contents
[%%expect.error {|
Line 1, characters 34-35:
1 | let foo (x @ write uncontended) = x.contents
                                      ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let foo (x @ read) = x.contents

let foo (x @ read contended) = x.contents
[%%expect.error {|
Line 3, characters 31-32:
3 | let foo (x @ read contended) = x.contents
                                   ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "contents" is being read.
|}]

let foo (x @ read corrupted) = x.contents
[%%expect.error {|
Line 1, characters 31-32:
1 | let foo (x @ read corrupted) = x.contents
                                   ^
Error: This value is "corrupted"
       but is expected to be "shared" or "uncontended"
         because its mutable field "contents" is being read.
|}]

let foo (x @ read uncontended) = x.contents

let foo (x @ read_write) = x.contents

let foo (x @ read_write contended) = x.contents
[%%expect.error {|
Line 5, characters 37-38:
5 | let foo (x @ read_write contended) = x.contents
                                         ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "contents" is being read.
|}]

let foo (x @ read_write corrupted) = x.contents
[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (x @ read_write corrupted) = x.contents
                                         ^
Error: This value is "corrupted"
       but is expected to be "shared" or "uncontended"
         because its mutable field "contents" is being read.
|}]

let foo (x @ read_write shared) = x.contents

let foo (x @ immutable) a = x := a
[%%expect.error {|
Line 3, characters 28-29:
3 | let foo (x @ immutable) a = x := a
                                ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

let foo (x @ immutable corrupted) a = x := a
[%%expect.error {|
Line 1, characters 38-39:
1 | let foo (x @ immutable corrupted) a = x := a
                                          ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

let foo (x @ immutable shared) a = x := a
[%%expect.error {|
Line 1, characters 35-36:
1 | let foo (x @ immutable shared) a = x := a
                                       ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

let foo (x @ immutable uncontended) a = x := a
[%%expect.error {|
Line 1, characters 40-41:
1 | let foo (x @ immutable uncontended) a = x := a
                                            ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

(* CR nmatschke: These should work, but we need to update stdlib. *)

let foo (x @ write) a = x := a
[%%expect.error {|
Line 1, characters 24-25:
1 | let foo (x @ write) a = x := a
                            ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ write shared) a = x := a
[%%expect.error {|
Line 1, characters 31-32:
1 | let foo (x @ write shared) a = x := a
                                   ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ write corrupted) a = x := a
[%%expect.error {|
Line 1, characters 34-35:
1 | let foo (x @ write corrupted) a = x := a
                                      ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ write uncontended) a = x := a
[%%expect.error {|
Line 1, characters 36-37:
1 | let foo (x @ write uncontended) a = x := a
                                        ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ read) a = x := a
[%%expect.error {|
Line 1, characters 23-24:
1 | let foo (x @ read) a = x := a
                           ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read contended) a = x := a
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (x @ read contended) a = x := a
                                     ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read corrupted) a = x := a
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (x @ read corrupted) a = x := a
                                     ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read uncontended) a = x := a
[%%expect.error {|
Line 1, characters 35-36:
1 | let foo (x @ read uncontended) a = x := a
                                       ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read_write) a = x := a

let foo (x @ read_write contended) a = x := a
[%%expect.error {|
Line 3, characters 39-40:
3 | let foo (x @ read_write contended) a = x := a
                                           ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (x @ read_write shared) a = x := a
[%%expect.error {|
Line 1, characters 36-37:
1 | let foo (x @ read_write shared) a = x := a
                                        ^
Error: This value is "shared" but is expected to be "uncontended".
|}]

let foo (x @ immutable) = !x
[%%expect.error {|
Line 1, characters 27-28:
1 | let foo (x @ immutable) = !x
                               ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

(* CR dkalinichenko: update Stdlib to reflect required visibility and contention. *)

let foo (x @ immutable shared) = !x
[%%expect.error {|
Line 1, characters 34-35:
1 | let foo (x @ immutable shared) = !x
                                      ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

let foo (x @ immutable corrupted) = !x
[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (x @ immutable corrupted) = !x
                                         ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

let foo (x @ immutable uncontended) = !x
[%%expect.error {|
Line 1, characters 39-40:
1 | let foo (x @ immutable uncontended) = !x
                                           ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

let foo (x @ write) = !x
[%%expect.error {|
Line 1, characters 23-24:
1 | let foo (x @ write) = !x
                           ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ write shared) = !x
[%%expect.error {|
Line 1, characters 30-31:
1 | let foo (x @ write shared) = !x
                                  ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ write corrupted) = !x
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (x @ write corrupted) = !x
                                     ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ write uncontended) = !x
[%%expect.error {|
Line 1, characters 35-36:
1 | let foo (x @ write uncontended) = !x
                                       ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (x @ read) = !x
[%%expect.error {|
Line 1, characters 22-23:
1 | let foo (x @ read) = !x
                          ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read contended) = !x
[%%expect.error {|
Line 1, characters 32-33:
1 | let foo (x @ read contended) = !x
                                    ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read corrupted) = !x
[%%expect.error {|
Line 1, characters 32-33:
1 | let foo (x @ read corrupted) = !x
                                    ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read uncontended) = !x
[%%expect.error {|
Line 1, characters 34-35:
1 | let foo (x @ read uncontended) = !x
                                      ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (x @ read_write) = !x

let foo (x @ read_write contended) = !x
[%%expect.error {|
Line 3, characters 38-39:
3 | let foo (x @ read_write contended) = !x
                                          ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let foo (x @ read_write shared) = !x
[%%expect.error {|
Line 1, characters 35-36:
1 | let foo (x @ read_write shared) = !x
                                       ^
Error: This value is "shared" but is expected to be "uncontended".
|}]

let foo (x @ read_write corrupted) = !x
[%%expect.error {|
Line 1, characters 38-39:
1 | let foo (x @ read_write corrupted) = !x
                                          ^
Error: This value is "corrupted" but is expected to be "uncontended".
|}]

(* API that uses the [sync_data] kind. *)

module Atomic : sig @@ stateless
  type !'a t : sync_data with 'a @@ contended

  val make : 'a -> 'a t
  val get : 'a t @ read -> 'a
  val set : 'a t @ write -> 'a -> unit
  val exchange : 'a t -> 'a -> 'a
end = struct
  type !'a t : sync_data with 'a @@ contended

  external make : 'a -> 'a t @@ stateless = "%makemutable"
  external get : 'a t @ read -> 'a @@ stateless = "%atomic_load"
  external set : 'a t @ write -> 'a -> unit @@ stateless = "%atomic_set"
  external exchange : 'a t -> 'a -> 'a @@ stateless = "%atomic_exchange"
end


(* Simple checks of Atomic API *)
let foo (a @ read) = Atomic.set a 42
[%%expect.error {|
Line 19, characters 32-33:
19 | let foo (a @ read) = Atomic.set a 42
                                     ^
Error: This value is "read" but is expected to be "write" or "read_write".
|}]

let foo (a @ write) = Atomic.set a 42

let foo (a @ read_write) = Atomic.set a 0

let foo (a @ immutable) = Atomic.set a 9
[%%expect.error {|
Line 5, characters 37-38:
5 | let foo (a @ immutable) = Atomic.set a 9
                                         ^
Error: This value is "immutable" but is expected to be "write" or "read_write".
|}]

let foo (a @ read) = Atomic.get a

let foo (a @ write) = Atomic.get a
[%%expect.error {|
Line 3, characters 33-34:
3 | let foo (a @ write) = Atomic.get a
                                     ^
Error: This value is "write" but is expected to be "read" or "read_write".
|}]

let foo (a @ read_write) = Atomic.get a

let foo (a @ immutable) = Atomic.get a
[%%expect.error {|
Line 3, characters 37-38:
3 | let foo (a @ immutable) = Atomic.get a
                                         ^
Error: This value is "immutable" but is expected to be "read" or "read_write".
|}]

let foo (a @ read) = Atomic.exchange a 42
[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (a @ read) = Atomic.exchange a 42
                                         ^
Error: This value is "read" but is expected to be "read_write".
|}]

let foo (a @ write) = Atomic.exchange a 42
[%%expect.error {|
Line 1, characters 38-39:
1 | let foo (a @ write) = Atomic.exchange a 42
                                          ^
Error: This value is "write" but is expected to be "read_write".
|}]

let foo (a @ read_write) = Atomic.exchange a 42

let foo (a @ immutable) = Atomic.exchange a 42
[%%expect.error {|
Line 3, characters 42-43:
3 | let foo (a @ immutable) = Atomic.exchange a 42
                                              ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

(* Closing over use of read_write gives stateful *)
let foo () =
    let a = Atomic.make 42 in
    let bar () = Atomic.exchange a 1 in
    let _ @ stateless = bar in
    ()
[%%expect.error {|
Line 4, characters 24-27:
4 |     let _ @ stateless = bar in
                            ^^^
Error: This value is "stateful"
         because it contains a usage (of the value "a" at line 3, characters 33-34)
         which is expected to be "read_write".
       However, the highlighted expression is expected to be "stateless".
|}]

(* Closing over use of write gives writing *)
let foo () =
    let a = Atomic.make 42 in
    let bar () = Atomic.set a 1 in
    let _ @ stateless = bar in
    ()
[%%expect.error {|
Line 4, characters 24-27:
4 |     let _ @ stateless = bar in
                            ^^^
Error: This value is "writing"
         because it contains a usage (of the value "a" at line 3, characters 28-29)
         which is expected to be "write" or "read_write".
       However, the highlighted expression is expected to be "stateless".
|}]

(* Closing over use of read gives reading *)
let foo () =
    let a = Atomic.make 42 in
    let bar () = Atomic.get a in
    let _ @ stateless = bar in
    ()
[%%expect.error {|
Line 4, characters 24-27:
4 |     let _ @ stateless = bar in
                            ^^^
Error: This value is "reading"
         because it contains a usage (of the value "a" at line 3, characters 28-29)
         which is expected to be "read" or "read_write".
       However, the highlighted expression is expected to be "stateless".
|}]

let foo : int Atomic.t @ read_write -> (unit -> int) @ stateless =
    fun a () -> Atomic.exchange a 2
[%%expect.error {|
Line 2, characters 8-9:
2 |     fun a () -> Atomic.exchange a 2
            ^
Error: The pattern is "immutable"
         because it is used inside the function at line 2, characters 4-35
         which is expected to be "stateless".
       However, the pattern highlighted is expected to be "read_write".
|}]

let foo : int Atomic.t @ write -> (unit -> unit) @ stateless =
    fun a () -> Atomic.set a 2
[%%expect.error {|
Line 2, characters 8-9:
2 |     fun a () -> Atomic.set a 2
            ^
Error: The pattern is "immutable"
         because it is used inside the function at line 2, characters 4-30
         which is expected to be "stateless".
       However, the pattern highlighted is expected to be "write" or "read_write".
|}]

let foo : int Atomic.t @ read -> (unit -> int) @ stateless =
    fun a () -> Atomic.get a
[%%expect.error {|
Line 2, characters 8-9:
2 |     fun a () -> Atomic.get a
            ^
Error: The pattern is "immutable"
         because it is used inside the function at line 2, characters 4-28
         which is expected to be "stateless".
       However, the pattern highlighted is expected to be "read" or "read_write".
|}]

let foo @ stateless =
    let a @ read_write = Atomic.make 42 in
    fun () -> Atomic.exchange a 0
[%%expect.error {|
Line 3, characters 30-31:
3 |     fun () -> Atomic.exchange a 0
                                  ^
Error: This value is "immutable"
         because it is used inside the function at line 3, characters 4-33
         which is expected to be "stateless".
       However, the highlighted expression is expected to be "read_write".
|}]

let foo @ stateless =
    let a @ write = Atomic.make 42 in
    fun () -> Atomic.set a 0
[%%expect.error {|
Line 3, characters 25-26:
3 |     fun () -> Atomic.set a 0
                             ^
Error: This value is "immutable"
         because it is used inside the function at line 3, characters 4-28
         which is expected to be "stateless".
       However, the highlighted expression is expected to be "write" or "read_write".
|}]

let foo @ stateless =
    let a @ read = Atomic.make 42 in
    fun () -> Atomic.get a
[%%expect.error {|
Line 3, characters 25-26:
3 |     fun () -> Atomic.get a
                             ^
Error: This value is "immutable"
         because it is used inside the function at line 3, characters 4-26
         which is expected to be "stateless".
       However, the highlighted expression is expected to be "read" or "read_write".
|}]

(* Closing over a stateful value also gives stateful. *)

let foo (f : (unit -> unit) @ stateful) @ stateful = fun () -> f ()

let foo (f : (unit -> unit) @ stateful) @ stateless = fun () -> f ()
[%%expect.error {|
Line 3, characters 64-65:
3 | let foo (f : (unit -> unit) @ stateful) @ stateless = fun () -> f ()
                                                                    ^
Error: The value "f" is "stateful"
       but is expected to be "stateless"
         because it is used inside the function at line 3, characters 54-68
         which is expected to be "stateless".
|}]

let foo (f : (unit -> unit) @ stateful portable) @ stateless = fun () -> f ()
[%%expect.error {|
Line 1, characters 73-74:
1 | let foo (f : (unit -> unit) @ stateful portable) @ stateless = fun () -> f ()
                                                                             ^
Error: The value "f" is "stateful"
       but is expected to be "stateless"
         because it is used inside the function at line 1, characters 63-77
         which is expected to be "stateless".
|}]

(* Closing over an writing value also gives writing. *)

let foo (f : (unit -> unit) @ writing) @ writing = fun () -> f ()

let foo (f : (unit -> unit) @ writing) @ stateless = fun () -> f ()
[%%expect.error {|
Line 3, characters 63-64:
3 | let foo (f : (unit -> unit) @ writing) @ stateless = fun () -> f ()
                                                                   ^
Error: The value "f" is "writing"
       but is expected to be "stateless"
         because it is used inside the function at line 3, characters 53-67
         which is expected to be "stateless".
|}]

let foo (f : (unit -> unit) @ writing portable) @ stateless = fun () -> f ()
[%%expect.error {|
Line 1, characters 72-73:
1 | let foo (f : (unit -> unit) @ writing portable) @ stateless = fun () -> f ()
                                                                            ^
Error: The value "f" is "writing"
       but is expected to be "stateless"
         because it is used inside the function at line 1, characters 62-76
         which is expected to be "stateless".
|}]

(* Closing over an reading value also gives reading. *)

let foo (f : (unit -> unit) @ reading) @ reading = fun () -> f ()

let foo (f : (unit -> unit) @ reading) @ stateless = fun () -> f ()
[%%expect.error {|
Line 3, characters 63-64:
3 | let foo (f : (unit -> unit) @ reading) @ stateless = fun () -> f ()
                                                                   ^
Error: The value "f" is "reading"
       but is expected to be "stateless"
         because it is used inside the function at line 3, characters 53-67
         which is expected to be "stateless".
|}]

let foo (f : (unit -> unit) @ reading portable) @ stateless = fun () -> f ()
[%%expect.error {|
Line 1, characters 72-73:
1 | let foo (f : (unit -> unit) @ reading portable) @ stateless = fun () -> f ()
                                                                            ^
Error: The value "f" is "reading"
       but is expected to be "stateless"
         because it is used inside the function at line 1, characters 62-76
         which is expected to be "stateless".
|}]

(* Testing defaulting  *)

(* [stateless] => [portable]. *)

let default : 'a @ stateless -> 'a @ portable = fun x -> x

let override : 'a @ stateless shareable -> 'a @ portable = fun x -> x
[%%expect.error {|
Line 3, characters 68-69:
3 | let override : 'a @ stateless shareable -> 'a @ portable = fun x -> x
                                                                        ^
Error: This value is "shareable" but is expected to be "portable".
|}]

let override : 'a @ stateless corruptible -> 'a @ portable = fun x -> x
[%%expect.error {|
Line 1, characters 70-71:
1 | let override : 'a @ stateless corruptible -> 'a @ portable = fun x -> x
                                                                          ^
Error: This value is "corruptible" but is expected to be "portable".
|}]

let override : 'a @ stateless nonportable -> 'a @ portable = fun x -> x
[%%expect.error {|
Line 1, characters 70-71:
1 | let override : 'a @ stateless nonportable -> 'a @ portable = fun x -> x
                                                                          ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* [reading] => [shareable]. *)

let default : 'a @ reading -> 'a @ shareable = fun x -> x

let override : 'a @ reading nonportable -> 'a @ shareable = fun x -> x
[%%expect.error {|
Line 3, characters 69-70:
3 | let override : 'a @ reading nonportable -> 'a @ shareable = fun x -> x
                                                                         ^
Error: This value is "nonportable" but is expected to be "shareable".
|}]

(* [writing] => [corruptible] *)

let fails : 'a @ writing -> 'a @ shareable = fun x -> x
[%%expect.error {|
Line 1, characters 54-55:
1 | let fails : 'a @ writing -> 'a @ shareable = fun x -> x
                                                          ^
Error: This value is "corruptible" but is expected to be "shareable".
|}]

let succeeds : 'a @ writing shareable -> 'a @ shareable = fun x -> x

(* [stateful] => [nonportable] *)

let fails : 'a @ reading -> 'a @ portable = fun x -> x
[%%expect.error {|
Line 5, characters 53-54:
5 | let fails : 'a @ reading -> 'a @ portable = fun x -> x
                                                         ^
Error: This value is "shareable" but is expected to be "portable".
|}]

let succeeds : 'a @ reading portable -> 'a @ portable = fun x -> x

let fails : 'a @ writing -> 'a @ portable = fun x -> x
[%%expect.error {|
Line 3, characters 53-54:
3 | let fails : 'a @ writing -> 'a @ portable = fun x -> x
                                                         ^
Error: This value is "corruptible" but is expected to be "portable".
|}]

let succeeds : 'a @ writing portable -> 'a @ portable = fun x -> x

let fails : 'a @ stateful -> 'a @ portable = fun x -> x
[%%expect.error {|
Line 3, characters 54-55:
3 | let fails : 'a @ stateful -> 'a @ portable = fun x -> x
                                                          ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

let succeeds : 'a @ stateful portable -> 'a @ portable = fun x -> x

(* Modalities. *)

type 'a t = { x : 'a @@ stateless }

let get : 'a t -> 'a @ portable = fun t -> t.x
[%%expect.error {|
Line 5, characters 0-35:
5 | type 'a t = { x : 'a @@ stateless }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 17, characters 0-70:
17 | type t : value mod write = { v : middle_payload @@ write } [@@unboxed]
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 4-20:
1 | let write_from_write (x : t @ write) : t @ read_write = x
        ^^^^^^^^^^^^^^^^
  The value "write_from_write" has no valid type if "t/2" is shadowed.
|}]

(* [immutable] => [contended]. *)

let default : 'a @ contended -> ('a @ immutable -> 'b) -> 'b = fun x f -> f x

let override : 'a @ contended -> ('a @ immutable uncontended -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 3, characters 89-90:
3 | let override : 'a @ contended -> ('a @ immutable uncontended -> 'b) -> 'b = fun x f -> f x
                                                                                             ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let override : 'a @ contended -> ('a @ immutable shared -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 1, characters 84-85:
1 | let override : 'a @ contended -> ('a @ immutable shared -> 'b) -> 'b = fun x f -> f x
                                                                                        ^
Error: This value is "contended" but is expected to be "shared" or "uncontended".
|}]

let override : 'a @ contended -> ('a @ immutable corrupted -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 1, characters 87-88:
1 | let override : 'a @ contended -> ('a @ immutable corrupted -> 'b) -> 'b = fun x f -> f x
                                                                                           ^
Error: This value is "contended"
       but is expected to be "corrupted" or "uncontended".
|}]

(* [read] => [shared]. *)

let default : 'a @ shared -> ('a @ read -> 'b) -> 'b = fun x f -> f x

let default : 'a @ contended -> ('a @ read -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 3, characters 71-72:
3 | let default : 'a @ contended -> ('a @ read -> 'b) -> 'b = fun x f -> f x
                                                                           ^
Error: This value is "contended" but is expected to be "shared" or "uncontended".
|}]

let override : 'a @ contended -> ('a @ read uncontended -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 1, characters 84-85:
1 | let override : 'a @ contended -> ('a @ read uncontended -> 'b) -> 'b = fun x f -> f x
                                                                                        ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let override : 'a @ contended -> ('a @ read contended -> 'b) -> 'b = fun x f -> f x

(* [write] => [corrupted] *)

let default : 'a @ corrupted -> ('a @ write -> 'b) -> 'b = fun x f -> f x

let default : 'a @ contended -> ('a @ write -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 7, characters 72-73:
7 | let default : 'a @ contended -> ('a @ write -> 'b) -> 'b = fun x f -> f x
                                                                            ^
Error: This value is "contended"
       but is expected to be "corrupted" or "uncontended".
|}]

let override : 'a @ contended -> ('a @ write uncontended -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 1, characters 85-86:
1 | let override : 'a @ contended -> ('a @ write uncontended -> 'b) -> 'b = fun x f -> f x
                                                                                         ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let override : 'a @ contended -> ('a @ write contended -> 'b) -> 'b = fun x f -> f x

(* [read_write] doesn't change the default. *)

let fails : 'a @ contended -> ('a @ read_write uncontended -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 5, characters 87-88:
5 | let fails : 'a @ contended -> ('a @ read_write uncontended -> 'b) -> 'b = fun x f -> f x
                                                                                           ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let fails : 'a @ contended -> ('a @ read_write shared -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 1, characters 82-83:
1 | let fails : 'a @ contended -> ('a @ read_write shared -> 'b) -> 'b = fun x f -> f x
                                                                                      ^
Error: This value is "contended" but is expected to be "shared" or "uncontended".
|}]

let fails : 'a @ contended -> ('a @ read_write -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 1, characters 75-76:
1 | let fails : 'a @ contended -> ('a @ read_write -> 'b) -> 'b = fun x f -> f x
                                                                               ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

let fails : 'a @ shared -> ('a @ read_write -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
Line 1, characters 72-73:
1 | let fails : 'a @ shared -> ('a @ read_write -> 'b) -> 'b = fun x f -> f x
                                                                            ^
Error: This value is "shared" but is expected to be "uncontended".
|}]

let succeeds : 'a @ contended -> ('a @ read_write contended -> 'b) -> 'b = fun x f -> f x

let succeeds : 'a @ shared -> ('a @ read_write shared -> 'b) -> 'b = fun x f -> f x

(* Modalities. *)

type 'a t1 = { x : 'a @@ immutable }

let get : 'a @ contended -> 'a t1 = fun x -> {x}

type 'a t2 = { y : 'a @@ read }

let get : 'a @ shared -> 'a t2 = fun y -> {y}

type 'a t3 = { z : 'a @@ write }

let get : 'a @ corrupted -> 'a t3 = fun z -> {z}

(* Interactions with lazy values. *)

(* [lazy_t @ stateless] capture values at [immutable]. *)
let foo (x : int ref) @ stateless = lazy (x.contents)
[%%expect.error {|
Line 22, characters 42-43:
22 | let foo (x : int ref) @ stateless = lazy (x.contents)
                                               ^
Error: This value is "immutable"
         because it is used inside the lazy expression at line 22, characters 36-53
         which is expected to be "stateless".
       However, the highlighted expression is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let zap (x : int ref) @ stateless = lazy (x.contents <- 3)
[%%expect.error {|
Line 1, characters 42-43:
1 | let zap (x : int ref) @ stateless = lazy (x.contents <- 3)
                                              ^
Error: This value is "immutable"
         because it is used inside the lazy expression at line 1, characters 36-58
         which is expected to be "stateless".
       However, the highlighted expression is expected to be "write" or "read_write"
         because its mutable field "contents" is being written.
|}]

(* [lazy_t @ reading] capture values at [read]. *)

let bat (x : int ref) @ reading = lazy (x.contents <- 4)
[%%expect.error {|
Line 1, characters 40-41:
1 | let bat (x : int ref) @ reading = lazy (x.contents <- 4)
                                            ^
Error: This value is "read"
         because it is used inside the lazy expression at line 1, characters 34-56
         which is expected to be "reading".
       However, the highlighted expression is expected to be "write" or "read_write"
         because its mutable field "contents" is being written.
|}]

let bar (x : int ref) @ reading = lazy (x.contents)

(* [lazy_t @ writing] capture values at [write]. *)

let biz (x : int ref) @ writing = lazy (x.contents <- 4)

let boz (x : int ref) @ writing = lazy (x.contents)
[%%expect.error {|
Line 7, characters 40-41:
7 | let boz (x : int ref) @ writing = lazy (x.contents)
                                            ^
Error: This value is "write"
         because it is used inside the lazy expression at line 7, characters 34-51
         which is expected to be "writing".
       However, the highlighted expression is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

let () =
  match bar {contents = 5} with
  | lazy 5 -> ()
  | _ -> assert false

(* [contended] lazy values can't be forced. *)
let fuz (x : int ref) @ reading immutable = lazy (x.contents)

let () =
  match fuz {contents = -1} with
  | lazy (-1) -> ()
  | _ -> assert false

(* But [immutable] lazy values can be, by design. *)
let baz (x : int ref) @ reading immutable uncontended = lazy (x.contents)

let () =
  match baz {contents = 42} with
  | lazy 42 -> ()
  | _ -> assert false

let zab () @ immutable uncontended = lazy (ref 5)

(* Forcing an [immutable] lazy returns an [immutable] value. *)
let () =
  match zab () with
  | lazy x ->
    x.contents <- 42;
    assert (x.contents = 42)
[%%expect.error {|
Line 28, characters 4-5:
28 |     x.contents <- 42;
         ^
Error: This value is "immutable"
       but is expected to be "write" or "read_write"
         because its mutable field "contents" is being written.
|}]

(* Forcing a [read] lazy returns a [read] value.*)
let zag () @ read uncontended = lazy (ref 42)

let () =
  match zag () with
  | lazy y ->
    assert (y.contents = 42);
    y.contents <- 24
[%%expect.error {|
Line 7, characters 4-5:
7 |     y.contents <- 24
        ^
Error: This value is "read"
       but is expected to be "write" or "read_write"
         because its mutable field "contents" is being written.
|}]

(* Forcing a [write] lazy returns a [write] value.*)
let zig () @ write uncontended = lazy (ref 42)

let () =
  match zig () with
  | lazy z ->
    z.contents <- 24;
    assert (z.contents = 24)
[%%expect.error {|
Line 7, characters 12-13:
7 |     assert (z.contents = 24)
                ^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its mutable field "contents" is being read.
|}]

(* Lattice structure: [read_write = 0] and [immutable = 1]. *)

let f : 'a @ read_write -> 'a @ read = fun x -> x

let f : 'a @ read_write -> 'a @ write = fun x -> x

let f : 'a @ read_write -> 'a @ immutable = fun x -> x

let f : 'a @ read -> 'a @ immutable = fun x -> x

let f : 'a @ write -> 'a @ immutable = fun x -> x

(* Lattice structure: [stateless = 0] and [stateful = 1]. *)

let f : 'a @ stateless -> 'a @ reading = fun x -> x

let f : 'a @ stateless -> 'a @ writing = fun x -> x

let f : 'a @ stateless -> 'a @ stateful = fun x -> x

let f : 'a @ reading -> 'a @ stateful = fun x -> x

let f : 'a @ writing -> 'a @ stateful = fun x -> x

(* Lattice structure: [read] and [write] are incomparable. *)

let f : 'a @ read -> 'a @ write = fun x -> x
[%%expect.error {|
Line 25, characters 43-44:
25 | let f : 'a @ read -> 'a @ write = fun x -> x
                                                ^
Error: This value is "read" but is expected to be "write" or "read_write".
|}]

let f : 'a @ write -> 'a @ read = fun x -> x
[%%expect.error {|
Line 1, characters 43-44:
1 | let f : 'a @ write -> 'a @ read = fun x -> x
                                               ^
Error: This value is "write" but is expected to be "read" or "read_write".
|}]

(* Lattice structure: [reading] and [writing] are incomparable. *)

let f : 'a @ reading -> 'a @ writing = fun x -> x
[%%expect.error {|
Line 1, characters 48-49:
1 | let f : 'a @ reading -> 'a @ writing = fun x -> x
                                                    ^
Error: This value is "reading" but is expected to be "writing".
|}]

let f : 'a @ writing -> 'a @ reading = fun x -> x
[%%expect.error {|
Line 1, characters 48-49:
1 | let f : 'a @ writing -> 'a @ reading = fun x -> x
                                                    ^
Error: This value is "writing" but is expected to be "reading".
|}]

(* Lattice structure: [read] and [write] join to become [immutable].

   We use module inclusion to check what the compiler infers without any
   mode annotations.

   The type the compiler gives up at depends on the order of the modes of the
   arguments. *)

module _ : sig
  val f : 'a @ read -> 'b @ write -> 'a * 'b @ immutable
end = struct
  let f a b = (a, b)
end

module _ : sig
  val f : 'a @ read -> 'b @ write -> 'a * 'b @ write
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 9-11, characters 6-3:
 9 | ......struct
10 |   let f a b = (a, b)
11 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b @ write -> 'a * 'b @ write end
       is not included in
         sig val f : 'a @ read -> 'b @ write -> 'a * 'b @ write end
       Values do not match:
         val f : 'a -> 'b @ write -> 'a * 'b @ write
       is not included in
         val f : 'a @ read -> 'b @ write -> 'a * 'b @ write
       The type "'a -> 'b @ write -> 'a * 'b @ write"
       is not compatible with the type
         "'a @ read -> 'b @ write -> 'a * 'b @ write"
       The argument mode was expected to be "write" or "read_write"
       because it is an element of the tuple at line 10, characters 14-20
       which is expected to be "write" or "read_write" but is "read"
|}]

module _ : sig
  val f : 'a @ read -> 'b @ write -> 'a * 'b @ read
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b @ write -> 'a * 'b @ immutable end
       is not included in
         sig val f : 'a @ read -> 'b @ write -> 'a * 'b @ read end
       Values do not match:
         val f : 'a -> 'b @ write -> 'a * 'b @ immutable
       is not included in
         val f : 'a @ read -> 'b @ write -> 'a * 'b @ read
       The type "'a -> 'b @ write -> 'a * 'b @ immutable"
       is not compatible with the type
         "'a @ read -> 'b @ write -> 'a * 'b @ read"
       Type "'b @ write -> 'a * 'b @ immutable" is not compatible with type
         "'b @ write -> 'a * 'b @ read"
       The return mode was expected to be "read" or "read_write" but is "write"
|}]

module _ : sig
  val f : 'a @ read -> 'b @ write -> 'a * 'b @ read_write
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b @ write -> 'a * 'b @ write end
       is not included in
         sig val f : 'a @ read -> 'b @ write -> 'a * 'b end
       Values do not match:
         val f : 'a -> 'b @ write -> 'a * 'b @ write
       is not included in
         val f : 'a @ read -> 'b @ write -> 'a * 'b
       The type "'a -> 'b @ write -> 'a * 'b @ write"
       is not compatible with the type "'a @ read -> 'b @ write -> 'a * 'b"
       Type "'b @ write -> 'a * 'b @ write" is not compatible with type
         "'b @ write -> 'a * 'b"
       The return mode was expected to be "read_write" but is "write"
|}]

module _ : sig
  val f : 'a @ write -> 'b @ read -> 'a * 'b @ write
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b @ read -> 'a * 'b @ immutable end
       is not included in
         sig val f : 'a @ write -> 'b @ read -> 'a * 'b @ write end
       Values do not match:
         val f : 'a -> 'b @ read -> 'a * 'b @ immutable
       is not included in
         val f : 'a @ write -> 'b @ read -> 'a * 'b @ write
       The type "'a -> 'b @ read -> 'a * 'b @ immutable"
       is not compatible with the type
         "'a @ write -> 'b @ read -> 'a * 'b @ write"
       Type "'b @ read -> 'a * 'b @ immutable" is not compatible with type
         "'b @ read -> 'a * 'b @ write"
       The return mode was expected to be "write" or "read_write" but is "read"
|}]

module _ : sig
  val f : 'a @ write -> 'b @ read -> 'a * 'b @ read
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b @ read -> 'a * 'b @ read end
       is not included in
         sig val f : 'a @ write -> 'b @ read -> 'a * 'b @ read end
       Values do not match:
         val f : 'a -> 'b @ read -> 'a * 'b @ read
       is not included in
         val f : 'a @ write -> 'b @ read -> 'a * 'b @ read
       The type "'a -> 'b @ read -> 'a * 'b @ read"
       is not compatible with the type
         "'a @ write -> 'b @ read -> 'a * 'b @ read"
       The argument mode was expected to be "read" or "read_write"
       because it is an element of the tuple at line 4, characters 14-20
       which is expected to be "read" or "read_write" but is "write"
|}]

module _ : sig
  val f : 'a @ write -> 'b @ read -> 'a * 'b @ read_write
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b @ read -> 'a * 'b @ read end
       is not included in
         sig val f : 'a @ write -> 'b @ read -> 'a * 'b end
       Values do not match:
         val f : 'a -> 'b @ read -> 'a * 'b @ read
       is not included in
         val f : 'a @ write -> 'b @ read -> 'a * 'b
       The type "'a -> 'b @ read -> 'a * 'b @ read"
       is not compatible with the type "'a @ write -> 'b @ read -> 'a * 'b"
       Type "'b @ read -> 'a * 'b @ read" is not compatible with type
         "'b @ read -> 'a * 'b"
       The return mode was expected to be "read_write" but is "read"
|}]

(* Lattice structure: [reading] and [writing] join to become [stateful].

   We use module inclusion to check what the compiler infers without any
   mode annotations.

   The type the compiler gives up at depends on the order of the modes of the
   arguments. *)

module _ : sig
  val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ stateful
end = struct
  let f a b = (a, b)
end

module _ : sig
  val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ writing
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 9-11, characters 6-3:
 9 | ......struct
10 |   let f a b = (a, b)
11 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ stateless -> 'b @ writing -> 'a * 'b @ writing end
       is not included in
         sig val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ writing end
       Values do not match:
         val f : 'a @ stateless -> 'b @ writing -> 'a * 'b @ writing
       is not included in
         val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ writing
       The type "'a @ stateless -> 'b @ writing -> 'a * 'b @ writing"
       is not compatible with the type
         "'a @ reading -> 'b @ writing -> 'a * 'b @ writing"
       The argument mode was expected to be "writing" but is "reading"
|}]

module _ : sig
  val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ reading
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b -> 'a * 'b end
       is not included in
         sig val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ reading end
       Values do not match:
         val f : 'a -> 'b -> 'a * 'b
       is not included in
         val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ reading
       The type "'a -> 'b -> 'a * 'b" is not compatible with the type
         "'a @ reading -> 'b @ writing -> 'a * 'b @ reading"
       Type "'b -> 'a * 'b" is not compatible with type
         "'b @ writing -> 'a * 'b @ reading"
       The return mode was expected to be "reading" but is "writing"
|}]

module _ : sig
  val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ stateless
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ writing -> 'b @ writing -> 'a * 'b @ writing end
       is not included in
         sig val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ stateless end
       Values do not match:
         val f : 'a @ writing -> 'b @ writing -> 'a * 'b @ writing
       is not included in
         val f : 'a @ reading -> 'b @ writing -> 'a * 'b @ stateless
       The type "'a @ writing -> 'b @ writing -> 'a * 'b @ writing"
       is not compatible with the type
         "'a @ reading -> 'b @ writing -> 'a * 'b @ stateless"
       Type "'b @ writing -> 'a * 'b @ writing" is not compatible with type
         "'b @ writing -> 'a * 'b @ stateless"
       The return mode was expected to be "stateless" but is "writing"
|}]

module _ : sig
  val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ writing
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b -> 'a * 'b end
       is not included in
         sig val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ writing end
       Values do not match:
         val f : 'a -> 'b -> 'a * 'b
       is not included in
         val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ writing
       The type "'a -> 'b -> 'a * 'b" is not compatible with the type
         "'a @ writing -> 'b @ reading -> 'a * 'b @ writing"
       Type "'b -> 'a * 'b" is not compatible with type
         "'b @ reading -> 'a * 'b @ writing"
       The return mode was expected to be "writing" but is "reading"
|}]

module _ : sig
  val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ reading
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ stateless -> 'b @ reading -> 'a * 'b @ reading end
       is not included in
         sig val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ reading end
       Values do not match:
         val f : 'a @ stateless -> 'b @ reading -> 'a * 'b @ reading
       is not included in
         val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ reading
       The type "'a @ stateless -> 'b @ reading -> 'a * 'b @ reading"
       is not compatible with the type
         "'a @ writing -> 'b @ reading -> 'a * 'b @ reading"
       The argument mode was expected to be "reading" but is "writing"
|}]

module _ : sig
  val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ stateless
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f a b = (a, b)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ reading -> 'b @ reading -> 'a * 'b @ reading end
       is not included in
         sig val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ stateless end
       Values do not match:
         val f : 'a @ reading -> 'b @ reading -> 'a * 'b @ reading
       is not included in
         val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ stateless
       The type "'a @ reading -> 'b @ reading -> 'a * 'b @ reading"
       is not compatible with the type
         "'a @ writing -> 'b @ reading -> 'a * 'b @ stateless"
       Type "'b @ reading -> 'a * 'b @ reading" is not compatible with type
         "'b @ reading -> 'a * 'b @ stateless"
       The return mode was expected to be "stateless" but is "reading"
|}]

(* Lattice structure: [read] and [write] meet to become [read_write].

   We use module inclusion to check what the compiler infers without any
   mode annotations. *)

type 'a read = { read : 'a @@ read } [@@unboxed]
type 'a write = { write : 'a @@ write } [@@unboxed]

module _ : sig
  val f : 'a * 'b @ read_write -> 'a read * 'b write
end = struct
  let f (a, b) = { read = a }, { write = b }
end

module _ : sig
  val f : 'a * 'b @ read -> 'a read * 'b write
end = struct
  let f (a, b) = { read = a }, { write = b }
end
[%%expect.error {|
Lines 12-14, characters 6-3:
12 | ......struct
13 |   let f (a, b) = { read = a }, { write = b }
14 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a * 'b @ read -> 'a read * 'b write @ read end
       is not included in
         sig val f : 'a * 'b @ read -> 'a read * 'b write end
       Values do not match:
         val f : 'a * 'b @ read -> 'a read * 'b write @ read
       is not included in
         val f : 'a * 'b @ read -> 'a read * 'b write
       The type "'a * 'b @ read -> 'a read * 'b write @ read"
       is not compatible with the type "'a * 'b @ read -> 'a read * 'b write"
       The return mode was expected to be "read_write" but is "read"
       because it is a tuple that contains the expression at line 13, characters 31-44
       which is "read"
       because it is a record whose field "write" is the expression at line 13, characters 41-42
       which is "read"
       because it is an element of the tuple at file "_none_", line 1
|}]

module _ : sig
  val f : 'a * 'b @ write -> 'a read * 'b write
end = struct
  let f (a, b) = { read = a }, { write = b }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f (a, b) = { read = a }, { write = b }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a * 'b @ write -> 'a read * 'b write @ write end
       is not included in
         sig val f : 'a * 'b @ write -> 'a read * 'b write end
       Values do not match:
         val f : 'a * 'b @ write -> 'a read * 'b write @ write
       is not included in
         val f : 'a * 'b @ write -> 'a read * 'b write
       The type "'a * 'b @ write -> 'a read * 'b write @ write"
       is not compatible with the type "'a * 'b @ write -> 'a read * 'b write"
       The return mode was expected to be "read_write" but is "write"
       because it is a tuple that contains the expression at line 4, characters 17-29
       which is "write"
       because it is a record whose field "read" is the expression at line 4, characters 26-27
       which is "write"
       because it is an element of the tuple at file "_none_", line 1
|}]

module _ : sig
  val f : 'a * 'b @ immutable -> 'a read * 'b write
end = struct
  let f (a, b) = { read = a }, { write = b }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f (a, b) = { read = a }, { write = b }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f : 'a * 'b @ immutable -> 'a read * 'b write @ immutable
         end
       is not included in
         sig val f : 'a * 'b @ immutable -> 'a read * 'b write end
       Values do not match:
         val f : 'a * 'b @ immutable -> 'a read * 'b write @ immutable
       is not included in
         val f : 'a * 'b @ immutable -> 'a read * 'b write
       The type "'a * 'b @ immutable -> 'a read * 'b write @ immutable"
       is not compatible with the type
         "'a * 'b @ immutable -> 'a read * 'b write"
       The return mode was expected to be "read_write" but is weaker than "write"
       because it is a tuple that contains the expression at line 4, characters 17-29
       which is "write"
       because it is a record whose field "read" (with some modality) is the expression at line 4, characters 26-27
|}]

(* Lattice structure: [reading] and [writing] meet to become [stateless].

   We use module inclusion to check what the compiler infers without any
   mode annotations. *)

type 'a reading = { reading : 'a @@ reading } [@@unboxed]
type 'a writing = { writing : 'a @@ writing } [@@unboxed]

module _ : sig
  val f : 'a * 'b @ stateless -> 'a reading * 'b writing
end = struct
  let f (a, b) = { reading = a }, { writing = b }
end

module _ : sig
  val f : 'a * 'b @ reading -> 'a reading * 'b writing
end = struct
  let f (a, b) = { reading = a }, { writing = b }
end
[%%expect.error {|
Lines 12-14, characters 6-3:
12 | ......struct
13 |   let f (a, b) = { reading = a }, { writing = b }
14 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a * 'b @ stateless -> 'a reading * 'b writing end
       is not included in
         sig val f : 'a * 'b @ reading -> 'a reading * 'b writing end
       Values do not match:
         val f : 'a * 'b @ stateless -> 'a reading * 'b writing
       is not included in
         val f : 'a * 'b @ reading -> 'a reading * 'b writing
       The type "'a * 'b @ stateless -> 'a reading * 'b writing"
       is not compatible with the type
         "'a * 'b @ reading -> 'a reading * 'b writing"
       The argument mode was expected to be stronger than "writing" but is "reading"
|}]

module _ : sig
  val f : 'a * 'b @ writing -> 'a reading * 'b writing
end = struct
  let f (a, b) = { reading = a }, { writing = b }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f (a, b) = { reading = a }, { writing = b }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a * 'b @ stateless -> 'a reading * 'b writing end
       is not included in
         sig val f : 'a * 'b @ writing -> 'a reading * 'b writing end
       Values do not match:
         val f : 'a * 'b @ stateless -> 'a reading * 'b writing
       is not included in
         val f : 'a * 'b @ writing -> 'a reading * 'b writing
       The type "'a * 'b @ stateless -> 'a reading * 'b writing"
       is not compatible with the type
         "'a * 'b @ writing -> 'a reading * 'b writing"
       The argument mode was expected to be stronger than "reading" but is "writing"
|}]

module _ : sig
  val f : 'a * 'b @ stateful -> 'a reading * 'b writing
end = struct
  let f (a, b) = { reading = a }, { writing = b }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f (a, b) = { reading = a }, { writing = b }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a * 'b @ stateless -> 'a reading * 'b writing end
       is not included in
         sig val f : 'a * 'b -> 'a reading * 'b writing end
       Values do not match:
         val f : 'a * 'b @ stateless -> 'a reading * 'b writing
       is not included in
         val f : 'a * 'b -> 'a reading * 'b writing
       The type "'a * 'b @ stateless -> 'a reading * 'b writing"
       is not compatible with the type "'a * 'b -> 'a reading * 'b writing"
       The argument mode was expected to be stronger than "reading" but is "stateful"
|}]

(* Modality composition: visibility. *)

type 'a read_write = { read_write : 'a @@ read_write }
type 'a immutable = { immutable : 'a @@ immutable }

let f ({ read_write } @ read_write) = read_write

let f ({ read_write } @ read) = read_write

let f ({ read_write } @ write) = read_write

let f ({ read_write } @ immutable) = read_write

let f ({ read } @ read_write) = read

let f ({ read } @ read) = read

let f ({ read } @ write) = read

let f ({ read } @ immutable) = read

let f ({ write } @ read_write) = write

let f ({ write } @ read) = write

let f ({ write } @ write) = write

let f ({ write } @ immutable) = write

let f ({ immutable } @ read_write) = immutable

let f ({ immutable } @ read) = immutable

let f ({ immutable } @ write) = immutable

let f ({ immutable } @ immutable) = immutable

(* Modality composition: statefulness.

   Note the return mode gets zapped to stateful without an annotation. *)

type 'a stateful = { stateful : 'a @@ stateful }
type 'a stateless = { stateless : 'a @@ stateless }

let f ({ stateful } @ stateful) = (stateful : @ stateful)

let f ({ stateful } @ reading) = (stateful : @ reading)

let f ({ stateful } @ writing) = (stateful : @ writing)

let f ({ stateful } @ stateless) = (stateful : @ stateless)

let f ({ reading } @ stateful) = (reading : @ reading)

let f ({ reading } @ reading) = (reading : @ reading)

let f ({ reading } @ writing) = (reading : @ stateless)

let f ({ reading } @ stateless) = (reading : @ stateless)

let f ({ writing } @ stateful) = (writing : @ writing)

let f ({ writing } @ reading) = (writing : @ stateless)

let f ({ writing } @ writing) = (writing : @ writing)

let f ({ writing } @ stateless) = (writing : @ stateless)

let f ({ stateless } @ stateful) = (stateless : @ stateless)

let f ({ stateless } @ reading) = (stateless : @ stateless)

let f ({ stateless } @ writing) = (stateless : @ stateless)

let f ({ stateless } @ stateless) = (stateless : @ stateless)

(* Mode crossing: visibility. *)

let f : type (a : value mod read). a @ immutable -> a @ write =
  fun x -> x

let f : type (a : value mod write). a @ immutable -> a @ read =
  fun x -> x

(* Mode crossing: statefulness. *)

let f : type (a : value mod reading). a @ writing -> a @ stateless =
  fun x -> x

let f : type (a : value mod writing). a @ reading -> a @ stateless =
  fun x -> x

(* CR nmatschke: These error messages are not very useful. At least you get better ones by
   annotating the function in the structure. *)

(* Force the compiler to pick a mode hint. This serves as a regression test for code which
   assumes axes are total orderings. *)
module _ : sig
  val f : unit -> unit @@ stateless
end = struct
  let r = ref ()
  let f () = r.contents; r.contents <- ()
end
[%%expect.error {|
Lines 98-101, characters 6-3:
 98 | ......struct
 99 |   let r = ref ()
100 |   let f () = r.contents; r.contents <- ()
101 | end
Error: Signature mismatch:
       Modules do not match:
         sig val r : unit ref val f : unit -> unit end @ stateful
       is not included in
         sig val f : unit -> unit @@ stateless end @ stateful
       Values do not match:
         val f : unit -> unit (* in a structure at stateful *)
       is not included in
         val f : unit -> unit @@ stateless (* in a structure at stateful *)
       The first is weaker than "writing"
         because it contains a usage (of the value "r" at line 100, characters 25-26)
         which is expected to be "write" or "read_write"
         because its mutable field "contents" is being written.
       However, the second is "stateless".
|}]

(* The same, but purely comonadic. *)
module _ : sig
  val f : unit -> unit @@ stateless
end = struct
  let r = ref ()
  let get () = r.contents
  let set () = r.contents <- ()
  let f () = get (); set ()
end
[%%expect.error {|
Lines 3-8, characters 6-3:
3 | ......struct
4 |   let r = ref ()
5 |   let get () = r.contents
6 |   let set () = r.contents <- ()
7 |   let f () = get (); set ()
8 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val r : unit ref
           val get : unit -> unit
           val set : unit -> unit
           val f : unit -> unit
         end @ stateful
       is not included in
         sig val f : unit -> unit @@ stateless end @ stateful
       Values do not match:
         val f : unit -> unit (* in a structure at stateful *)
       is not included in
         val f : unit -> unit @@ stateless (* in a structure at stateful *)
       The first is weaker than "writing"
         because it closes over the value "set" at line 7, characters 21-24
         which is "writing"
         because it contains a usage (of the value "r" at line 6, characters 15-16)
         which is expected to be "write" or "read_write"
         because its mutable field "contents" is being written.
       However, the second is "stateless".
|}]
