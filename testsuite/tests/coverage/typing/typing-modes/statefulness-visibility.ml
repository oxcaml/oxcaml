(* TEST
   flags = "-w -220";
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/typing-modes/statefulness-visibility.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type middle_payload
[%%expect.type {|
type middle_payload
|}]
type s : value mod read = { v : middle_payload @@ read } [@@unboxed]
[%%expect.type {|
type s = { v : middle_payload @@ read; } [@@unboxed]
|}]
type t : value mod write = { v : middle_payload @@ write } [@@unboxed]
[%%expect.type {|
type t = { v : middle_payload @@ write; } [@@unboxed]
|}]
type u : value mod reading = { v : middle_payload @@ reading } [@@unboxed]
[%%expect.type {|
type u = { v : middle_payload @@ reading; } [@@unboxed]
|}]
type v : value mod writing = { v : middle_payload @@ writing } [@@unboxed]
[%%expect.type {|
type v = { v : middle_payload @@ writing; } [@@unboxed]
|}]
type s_arrow : value mod read = { f : (int -> int) @@ read } [@@unboxed]
[%%expect.type {|
type s_arrow = { f : int -> int @@ read; } [@@unboxed]
|}]
type t_arrow : value mod write = { f : (int -> int) @@ write } [@@unboxed]
[%%expect.type {|
type t_arrow = { f : int -> int @@ write; } [@@unboxed]
|}]

let read_no_cross (x : s @ immutable) : s @ read = x
[%%expect.error {|
File "_", line 1, characters 51-52:
Error: This value is write because it crosses with something
         which is immutable.
       However, the highlighted expression is expected to be read or read_write.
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
[%%expect.type {|
module Atomic :
  sig
    type !'a t : sync_data with 'a @@ contended
    val make : 'a -> 'a t @@ stateless
    val get : 'a t @ read -> 'a @@ stateless
    val set : 'a t @ write -> 'a -> unit @@ stateless
    val exchange : 'a t -> 'a -> 'a @@ stateless
  end
|}]

let foo : int Atomic.t @ read_write -> (unit -> int) @ stateless =
    fun a () -> Atomic.exchange a 2
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: The pattern is immutable
         because it is used inside the function at file "<phrase_9>", line 1, characters 4-35
         which is expected to be stateless.
       However, the pattern highlighted is expected to be read_write.
|}]

(* Closing over an writing value also gives writing. *)
let foo (f : (unit -> unit) @ writing) @ writing = fun () -> f ()
[%%expect.type {|
val foo : (unit -> unit) @ writing -> (unit -> unit) @ writing
|}]

(* Closing over an reading value also gives reading. *)
let foo (f : (unit -> unit) @ reading) @ reading = fun () -> f ()
[%%expect.type {|
val foo : (unit -> unit) @ reading -> (unit -> unit) @ reading
|}]

let override : 'a @ stateless corruptible -> 'a @ portable = fun x -> x
[%%expect.error {|
File "_", line 1, characters 70-71:
Error: This value is corruptible but is expected to be portable.
|}]

let override : 'a @ contended -> ('a @ immutable corrupted -> 'b) -> 'b = fun x f -> f x
[%%expect.error {|
File "_", line 1, characters 87-88:
Error: This value is contended
       but is expected to be corrupted or uncontended.
|}]

module _ : sig
  val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ reading
end = struct
  let f a b = (a, b)
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ stateless -> 'b @ reading -> 'a * 'b @ reading end
       is not included in
         sig val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ reading end
       Values do not match:
         val f : 'a @ stateless -> 'b @ reading -> 'a * 'b @ reading
       is not included in
         val f : 'a @ writing -> 'b @ reading -> 'a * 'b @ reading
       The type 'a @ stateless -> 'b @ reading -> 'a * 'b @ reading
       is not compatible with the type
         'a @ writing -> 'b @ reading -> 'a * 'b @ reading
       The argument mode was expected to be reading but is writing
       File "<phrase_14>", line 1, characters 2-59: Expected declaration
       File "<phrase_14>", line 3, characters 6-7: Actual declaration
|}]

(* Lattice structure: [read] and [write] meet to become [read_write].

   We use module inclusion to check what the compiler infers without any
   mode annotations. *)
type 'a read = { read : 'a @@ read } [@@unboxed]
[%%expect.type {|
type 'a read = { read : 'a @@ read; } [@@unboxed]
|}]
type 'a write = { write : 'a @@ write } [@@unboxed]
[%%expect.type {|
type 'a write = { write : 'a @@ write; } [@@unboxed]
|}]

module _ : sig
  val f : 'a * 'b @ read -> 'a read * 'b write
end = struct
  let f (a, b) = { read = a }, { write = b }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a * 'b @ read -> 'a read * 'b write @ read end
       is not included in
         sig val f : 'a * 'b @ read -> 'a read * 'b write end
       Values do not match:
         val f : 'a * 'b @ read -> 'a read * 'b write @ read
       is not included in
         val f : 'a * 'b @ read -> 'a read * 'b write
       The type 'a * 'b @ read -> 'a read * 'b write @ read
       is not compatible with the type 'a * 'b @ read -> 'a read * 'b write
       The return mode was expected to be read_write but is read
       because it is a tuple that contains the expression at file "<phrase_17>", line 3, characters 31-44
       which is read
       because it is a record whose field write is the expression at file "<phrase_17>", line 3, characters 41-42
       which is read
       because it is an element of the tuple at file "_none_", line 1
       File "<phrase_17>", line 1, characters 2-46: Expected declaration
       File "<phrase_17>", line 3, characters 6-7: Actual declaration
|}]

module _ : sig
  val f : 'a * 'b @ immutable -> 'a read * 'b write
end = struct
  let f (a, b) = { read = a }, { write = b }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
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
       The type 'a * 'b @ immutable -> 'a read * 'b write @ immutable
       is not compatible with the type
         'a * 'b @ immutable -> 'a read * 'b write
       The return mode was expected to be read_write but is weaker than write
       because it is a tuple that contains the expression at file "<phrase_18>", line 3, characters 17-29
       which is write
       because it is a record whose field read (with some modality) is the expression at file "<phrase_18>", line 3, characters 26-27
       File "<phrase_18>", line 1, characters 2-51: Expected declaration
       File "<phrase_18>", line 3, characters 6-7: Actual declaration
|}]

(* Modality composition: visibility. *)
type 'a read_write = { read_write : 'a @@ read_write }
[%%expect.type {|
type 'a read_write = { read_write : 'a; }
|}]
type 'a immutable = { immutable : 'a @@ immutable }
[%%expect.type {|
type 'a immutable = { immutable : 'a @@ immutable; }
|}]

let f ({ write } @ write) = write
[%%expect.type {|
val f : 'a write @ write -> 'a @ write
|}]

(* Modality composition: statefulness.

   Note the return mode gets zapped to stateful without an annotation. *)
type 'a stateful = { stateful : 'a @@ stateful }
[%%expect.type {|
type 'a stateful = { stateful : 'a; }
|}]
type 'a stateless = { stateless : 'a @@ stateless }
[%%expect.type {|
type 'a stateless = { stateless : 'a @@ stateless; }
|}]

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
File "_", lines 2-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val r : unit ref val f : unit -> unit end @ stateful
       is not included in
         sig val f : unit -> unit @@ stateless end @ stateful
       Values do not match:
         val f : unit -> unit (* in a structure at stateful *)
       is not included in
         val f : unit -> unit @@ stateless (* in a structure at stateful *)
       The first is weaker than writing
         because it contains a usage (of the value r at file "<phrase_24>", line 4, characters 25-26)
         which is expected to be write or read_write
         because its mutable field contents is being written.
       However, the second is stateless.
       File "<phrase_24>", line 1, characters 2-35: Expected declaration
       File "<phrase_24>", line 4, characters 6-7: Actual declaration
|}]
