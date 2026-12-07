(* TEST
   include stdlib_stable;
   flags = "-w -220";
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type r = {mutable a : bytes; b : bytes}

include struct
let (best_bytes @ portable) : unit -> bytes @ portable uncontended
    = let open struct
      external magic_uncontended : 'a @ contended -> 'a @ uncontended
        @@ portable
        = "%identity"
    end in
    fun () -> magic_uncontended Bytes.empty
end
[%%expect.type {|
type r = { mutable a : bytes; b : bytes; }
val best_bytes : unit -> bytes @ portable
|}]

(* TESTING records *)

(* Reading/writing mutable field from contended record is rejected. Also note
    that the mutation error precedes type error. *)
let foo (r @ contended) = r.a <- 42
[%%expect.error {|
Line 1, characters 26-27:
1 | let foo (r @ contended) = r.a <- 42
                              ^
Error: This value is "contended"
       but is expected to be "corrupted" or "uncontended"
         because its mutable field "a" is being written.
|}]
[%%expect.type {|
|}]

let foo (r @ contended) = r.a
[%%expect.error {|
Line 1, characters 26-27:
1 | let foo (r @ contended) = r.a
                              ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
|}]
[%%expect.type {|
|}]

let foo (r @ contended) = {r with a = best_bytes ()}
[%%expect.type {|
val foo : r @ contended -> r @ contended
|}]

let foo (r @ contended) = {r with b = best_bytes ()}
[%%expect.error {|
Line 1, characters 27-28:
1 | let foo (r @ contended) = {r with b = best_bytes ()}
                               ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
|}]
[%%expect.type {|
|}]

(* Writing to a mutable field in a shared record is rejected *)
let foo (r @ shared) = r.a <- 42
[%%expect.error {|
Line 1, characters 23-24:
1 | let foo (r @ shared) = r.a <- 42
                           ^
Error: This value is "shared"
       but is expected to be "corrupted" or "uncontended"
         because its mutable field "a" is being written.
|}]
[%%expect.type {|
|}]

(* reading mutable field from shared record is fine *)
let foo (r @ shared) = r.a
[%%expect.type {|
val foo : r @ shared -> bytes @ shared
|}]

let foo (r @ shared) = {r with b = best_bytes ()}
[%%expect.type {|
val foo : r @ shared -> r @ shared
|}]

(* reading immutable field from contended record is fine *)
let foo (r @ contended) = r.b
[%%expect.type {|
val foo : r @ contended -> bytes @ contended
|}]

(* reading immutable field from corrupted record is fine *)
let foo (r @ corrupted) = r.b
[%%expect.type {|
val foo : r @ corrupted -> bytes @ corrupted
|}]

(* reading immutable field from shared record is fine *)
let foo (r @ shared) = r.b
[%%expect.type {|
val foo : r @ shared -> bytes @ shared
|}]

let foo (r @ shared) = {r with a = best_bytes ()}
[%%expect.type {|
val foo : r @ shared -> r @ shared
|}]

(* TESTING unboxed records with mutable fields. These behave like [r] above.
   Only reads are tested, since we cannot write to unboxed mutable fields. *)
type unboxed_r = #{ mutable a : bytes; b : bytes }
[%%expect.type {|
type unboxed_r = #{ mutable a : bytes; b : bytes; }
|}]

(* Reading mutable field from contended unboxed record is rejected *)
let read_mutable_from_contended (r : unboxed_r @ contended) = r.#a
[%%expect.error {|
Line 1, characters 62-63:
1 | let read_mutable_from_contended (r : unboxed_r @ contended) = r.#a
                                                                  ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
|}]
[%%expect.type {|
|}]

let read_mutable_from_contended_implicit (r : r# @ contended) = r.#a
[%%expect.error {|
Line 1, characters 64-65:
1 | let read_mutable_from_contended_implicit (r : r# @ contended) = r.#a
                                                                    ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
|}]
[%%expect.type {|
|}]

let update_overriding_mutable_from_contended (r : unboxed_r @ contended) =
  #{ r with a = best_bytes () }
let update_overriding_mutable_from_contended_implicit (r : r# @ contended) =
  #{ r with a = best_bytes () }
[%%expect.type {|
val update_overriding_mutable_from_contended :
  unboxed_r @ contended -> unboxed_r @ contended
val update_overriding_mutable_from_contended_implicit :
  r# @ contended -> r# @ contended
|}]

let update_keeping_mutable_from_contended (r : unboxed_r @ contended) =
  #{ r with b = best_bytes () }
[%%expect.error {|
Line 2, characters 5-6:
2 |   #{ r with b = best_bytes () }
         ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
|}]
[%%expect.type {|
|}]

let update_keeping_mutable_from_contended_implicit (r : r# @ contended) =
  #{ r with b = best_bytes () }
[%%expect.error {|
Line 2, characters 5-6:
2 |   #{ r with b = best_bytes () }
         ^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
|}]
[%%expect.type {|
|}]

(* reading mutable field from shared unboxed record is fine *)
let read_mutable_from_shared (r : unboxed_r @ shared) = r.#a
let read_mutable_from_shared_implicit (r : r# @ shared) = r.#a
let update_keeping_mutable_from_shared (r : unboxed_r @ shared) =
  #{ r with b = best_bytes () }
let update_keeping_mutable_from_shared_implicit (r : r# @ shared) =
  #{ r with b = best_bytes () }
let update_overriding_mutable_from_shared (r : unboxed_r @ shared) =
  #{ r with a = best_bytes () }
let update_overriding_mutable_from_shared_implicit (r : r# @ shared) =
  #{ r with a = best_bytes () }
[%%expect.type {|
val read_mutable_from_shared : unboxed_r @ shared -> bytes @ shared
val read_mutable_from_shared_implicit : r# @ shared -> bytes @ shared
val update_keeping_mutable_from_shared :
  unboxed_r @ shared -> unboxed_r @ shared
val update_keeping_mutable_from_shared_implicit : r# @ shared -> r# @ shared
val update_overriding_mutable_from_shared :
  unboxed_r @ shared -> unboxed_r @ shared
val update_overriding_mutable_from_shared_implicit :
  r# @ shared -> r# @ shared
|}]

(* reading immutable field from contended, corrupted or shared unboxed record is
   fine *)
let read_immutable_from_contended (r : unboxed_r @ contended) = r.#b
let read_immutable_from_contended_implicit (r : r# @ contended) = r.#b
let read_immutable_from_corrupted (r : unboxed_r @ corrupted) = r.#b
let read_immutable_from_corrupted_implicit (r : r# @ corrupted) = r.#b
let read_immutable_from_shared (r : unboxed_r @ shared) = r.#b
let read_immutable_from_shared_implicit (r : r# @ shared) = r.#b
[%%expect.type {|
val read_immutable_from_contended :
  unboxed_r @ contended -> bytes @ contended
val read_immutable_from_contended_implicit :
  r# @ contended -> bytes @ contended
val read_immutable_from_corrupted :
  unboxed_r @ corrupted -> bytes @ corrupted
val read_immutable_from_corrupted_implicit :
  r# @ corrupted -> bytes @ corrupted
val read_immutable_from_shared : unboxed_r @ shared -> bytes @ shared
val read_immutable_from_shared_implicit : r# @ shared -> bytes @ shared
|}]

(* Force top level to be uncontended and nonportable *)
let r @ contended = best_bytes ()
[%%expect.type {|
val r : bytes @@ contended
|}]

let r @ shared = best_bytes ()
[%%expect.type {|
val r : bytes @@ shared
|}]

let x @ portable = fun a -> a

let y @ portable = x
[%%expect.type {|
val x : 'a -> 'a
val y : 'a -> 'a
|}]

(* Closing over writing mutable field gives corruptible *)
let foo () =
    let r = {a = best_bytes (); b = best_bytes ()} in
    let bar () = r.a <- best_bytes () in
    let _ @ portable = bar in
    ()
[%%expect.error {|
Line 4, characters 23-26:
4 |     let _ @ portable = bar in
                           ^^^
Error: This value is "corruptible"
         because it contains a usage (of the value "r" at line 3, characters 17-18)
         which is expected to be "corrupted" or "uncontended"
         because its mutable field "a" is being written.
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* Closing over reading mutable field gives shareable *)
let foo () =
    let r = {a = best_bytes (); b = best_bytes ()} in
    let bar () = let _ = r.a in () in
    let _ @ portable = bar in
    ()
[%%expect.error {|
Line 4, characters 23-26:
4 |     let _ @ portable = bar in
                           ^^^
Error: This value is "shareable"
         because it contains a usage (of the value "r" at line 3, characters 25-26)
         which is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* Closing over reading and writing mutable field gives nonportable *)
(* CR nmatschke: We can't use the pattern above because the compiler complains
   about either [shareable] or [corruptible] before [nonportable]. The
   "allocated containing data" error is not great. *)
module _ : sig
  val bar : unit -> unit @@ portable
end = struct
  let r = {a = best_bytes (); b = best_bytes ()}
  let bar () = let _ = r.a in r.a <- best_bytes ()
end
[%%expect.error {|
Lines 3-6, characters 6-3:
3 | ......struct
4 |   let r = {a = best_bytes (); b = best_bytes ()}
5 |   let bar () = let _ = r.a in r.a <- best_bytes ()
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig val r : r val bar : unit -> unit end @ nonportable
       is not included in
         sig val bar : unit -> unit @@ portable end @ nonportable
       Values do not match:
         val bar : unit -> unit (* in a structure at nonportable *)
       is not included in
         val bar : unit -> unit @@ portable (* in a structure at nonportable *)
       The first is weaker than "corruptible"
         because it contains a usage (of the value "r" at line 5, characters 30-31)
         which is expected to be "corrupted" or "uncontended"
         because its mutable field "a" is being written.
       However, the second is "portable".
|}]
[%%expect.type {|
|}]

(* For completeness: the error we get for shareable *)
module _ : sig
  val bar : unit -> unit @@ portable
end = struct
  let r = {a = best_bytes (); b = best_bytes ()}
  let bar () = let _ = r.a in ()
end

[%%expect.error {|
Lines 3-6, characters 6-3:
3 | ......struct
4 |   let r = {a = best_bytes (); b = best_bytes ()}
5 |   let bar () = let _ = r.a in ()
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig val r : r val bar : unit -> unit end @ shareable
       is not included in
         sig val bar : unit -> unit @@ portable end @ nonportable
       Values do not match:
         val bar : unit -> unit (* in a structure at shareable *)
       is not included in
         val bar : unit -> unit @@ portable (* in a structure at nonportable *)
       The first is "shareable"
         because it contains a usage (of the value "r" at line 5, characters 23-24)
         which is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
       However, the second is "portable".
|}]
[%%expect.type {|
|}]

(* For completeness: the error we get for corruptible *)
module _ : sig
  val bar : unit -> unit @@ portable
end = struct
  let r = {a = best_bytes (); b = best_bytes ()}
  let bar () = r.a <- best_bytes ()
end

[%%expect.error {|
Lines 3-6, characters 6-3:
3 | ......struct
4 |   let r = {a = best_bytes (); b = best_bytes ()}
5 |   let bar () = r.a <- best_bytes ()
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig val r : r val bar : unit -> unit end @ corruptible
       is not included in
         sig val bar : unit -> unit @@ portable end @ nonportable
       Values do not match:
         val bar : unit -> unit (* in a structure at corruptible *)
       is not included in
         val bar : unit -> unit @@ portable (* in a structure at nonportable *)
       The first is "corruptible"
         because it contains a usage (of the value "r" at line 5, characters 15-16)
         which is expected to be "corrupted" or "uncontended"
         because its mutable field "a" is being written.
       However, the second is "portable".
|}]
[%%expect.type {|
|}]

(* Closing over reading mutable field from shared value is shareable *)
let foo (r @ shared) =
    let bar () = let _ = r.a in () in
    let _ @ portable = bar in
    ()
[%%expect.error {|
Line 3, characters 23-26:
3 |     let _ @ portable = bar in
                           ^^^
Error: This value is "shareable"
         because it contains a usage (of the value "r" at line 2, characters 25-26)
         which is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* Closing over reading immutable field is OK *)
let foo () =
    let r @ portable = {a = best_bytes (); b = best_bytes ()} in
    let bar () = let _ = r.b in () in
    let _ @ portable = bar in
    ()
[%%expect.type {|
val foo : unit -> unit
|}]


(* TESTING arrays *)
(* reading/writing to array requires uncontended *)
let foo (r @ contended) = Array.set r 42 (best_bytes ())
[%%expect.error {|
Line 1, characters 36-37:
1 | let foo (r @ contended) = Array.set r 42 (best_bytes ())
                                        ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]
let foo (r @ contended) = Array.get r 42
[%%expect.error {|
Line 1, characters 36-37:
1 | let foo (r @ contended) = Array.get r 42
                                        ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]
let foo (r @ contended) =
    match r with
    | [| x; y |] -> ()
[%%expect.error {|
Line 3, characters 6-16:
3 |     | [| x; y |] -> ()
          ^^^^^^^^^^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its array elements is being read.
|}]
[%%expect.type {|
|}]
(* CR modes: Error message should mention array, not record. *)

let foo (r @ shared) = Array.set r 42 (best_bytes ())
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (r @ shared) = Array.set r 42 (best_bytes ())
                                     ^
Error: This value is "shared" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

(* The signature of Array.get could be generalized to expect shared rather than
   uncontended, but this would require a change to stdlib. For now the following
   test fails *)
(* CR modes: Fix this *)
let foo (r @ shared) = Array.get r 42
[%%expect.error {|
Line 1, characters 33-34:
1 | let foo (r @ shared) = Array.get r 42
                                     ^
Error: This value is "shared" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

(* Reading from a shared array is fine *)
let foo (r @ shared) =
    match r with
    | [| x; y |] -> ()
    | _ -> ()
[%%expect.type {|
val foo : 'a array @ shared -> unit
|}]

(* Closing over write gives nonportable *)
let foo () =
    let r = [| best_bytes (); best_bytes () |] in
    let bar () = Array.set r 0 (best_bytes ()) in
    let _ @ portable = bar in
    ()
[%%expect.error {|
Line 4, characters 23-26:
4 |     let _ @ portable = bar in
                           ^^^
Error: This value is "nonportable"
         because it contains a usage (of the value "r" at line 3, characters 27-28)
         which is expected to be "uncontended".
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* Closing over read gives nonportable *)
let foo () =
    let r = [| best_bytes (); best_bytes () |] in
    let bar () = Array.get r 0 in
    let _ @ portable = bar in
    ()
[%%expect.error {|
Line 4, characters 23-26:
4 |     let _ @ portable = bar in
                           ^^^
Error: This value is "nonportable"
         because it contains a usage (of the value "r" at line 3, characters 27-28)
         which is expected to be "uncontended".
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* Closing over Array.length doesn't force nonportable; but that needs a
   modified stdlib. Once modified the test is trivial. So we omit that. *)


(* OTHER TESTS *)
(* Closing over uncontended, shared, or corrupted but doesn't exploit that; the
   function is still portable. *)
let foo () =
    let r @ portable uncontended = best_bytes () in
    let bar () = let _ = r in () in
    let _ @ portable = bar in
    ()
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
    let r @ portable shared = best_bytes () in
    let bar () = let _ = r in () in
    let _ @ portable = bar in
    ()
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
    let r @ portable corrupted = best_bytes () in
    let bar () = let _ = r in () in
    let _ @ portable = bar in
    ()
[%%expect.type {|
val foo : unit -> unit
|}]

(* Closing over nonportable forces nonportable. *)
let foo () =
    let r @ nonportable = fun x -> x in
    let bar () = let _ = r in () in
    let _ @ portable = bar in
    ()
[%%expect.error {|
Line 4, characters 23-26:
4 |     let _ @ portable = bar in
                           ^^^
Error: This value is "nonportable"
         because it closes over the value "r" at line 3, characters 25-26
         which is "nonportable".
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* closing over nonportable gives nonportable *)
let foo : 'a @ nonportable contended -> (unit -> unit) @ portable = fun a () -> ()
[%%expect.error {|
Line 1, characters 68-82:
1 | let foo : 'a @ nonportable contended -> (unit -> unit) @ portable = fun a () -> ()
                                                                        ^^^^^^^^^^^^^^
Error: This function when partially applied returns a value which is "nonportable",
       but expected to be "portable".
|}]
[%%expect.type {|
|}]

(* closing over an uncontended use of a variable gives nonportable *)
let use_uncontended (x @ uncontended) = ()
[%%expect.type {|
val use_uncontended : 'a -> unit
|}]

let foo : 'a @ uncontended portable -> (unit -> unit) @ portable = fun a () -> use_uncontended a
[%%expect.error {|
Line 1, characters 71-72:
1 | let foo : 'a @ uncontended portable -> (unit -> unit) @ portable = fun a () -> use_uncontended a
                                                                           ^
Error: The pattern is "contended"
         because it is used inside the function at line 1, characters 67-96
         which is expected to be "portable".
       However, the pattern highlighted is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

(* closing over an uncontended variable without using it can be portable *)
let foo : 'a @ uncontended portable -> (unit -> unit) @ portable = fun _ () -> ()
[%%expect.type {|
val foo : 'a @ portable -> (unit -> unit) @ portable
|}]

(* closing over shared uses gives shareable *)
let use_shared (x @ shared) = ()
[%%expect.type {|
val use_shared : 'a @ shared -> unit
|}]

let foo : 'a @ shared portable -> (unit -> unit) @ portable = fun a () -> use_shared a
[%%expect.error {|
Line 1, characters 66-67:
1 | let foo : 'a @ shared portable -> (unit -> unit) @ portable = fun a () -> use_shared a
                                                                      ^
Error: The pattern is "contended"
         because it is used inside the function at line 1, characters 62-86
         which is expected to be "portable".
       However, the pattern highlighted is expected to be "shared" or "uncontended".
|}]
[%%expect.type {|
|}]

(* closing over a shared variable without using it can be portable *)
let foo : 'a @ shared portable -> (unit -> unit) @ portable = fun a () -> ()
[%%expect.type {|
val foo : 'a @ portable shared -> (unit -> unit) @ portable
|}]

(* closing over corrupted use gives corruptible *)
let use_corrupted (x @ corrupted) = ()
[%%expect.type {|
val use_corrupted : 'a @ corrupted -> unit
|}]

let foo : 'a @ corrupted portable -> (unit -> unit) @ portable = fun a () -> use_corrupted a
[%%expect.error {|
Line 1, characters 69-70:
1 | let foo : 'a @ corrupted portable -> (unit -> unit) @ portable = fun a () -> use_corrupted a
                                                                         ^
Error: The pattern is "contended"
         because it is used inside the function at line 1, characters 65-92
         which is expected to be "portable".
       However, the pattern highlighted is expected to be "corrupted" or "uncontended".
|}]
[%%expect.type {|
|}]

(* closing over corrupted without using it can be portable *)
let foo : 'a @ corrupted portable -> (unit -> unit) @ portable = fun a () -> ()
[%%expect.type {|
val foo : 'a @ portable corrupted -> (unit -> unit) @ portable
|}]

let foo : ('a @ contended portable -> (string -> string) @ portable) @ nonportable contended = fun a b -> best_bytes ()
(* CR layouts v2.8: arrows should cross contention. Internal ticket 5121. *)
[%%expect.error {|
Line 1, characters 106-119:
1 | let foo : ('a @ contended portable -> (string -> string) @ portable) @ nonportable contended = fun a b -> best_bytes ()
                                                                                                              ^^^^^^^^^^^^^
Error: This expression has type "bytes" but an expression was expected of type
         "string"
|}]
[%%expect.type {|
|}]

let foo : ('a @ contended portable -> (string -> string) @ portable) @ uncontended portable = fun a b -> best_bytes ()
[%%expect.error {|
Line 1, characters 105-118:
1 | let foo : ('a @ contended portable -> (string -> string) @ portable) @ uncontended portable = fun a b -> best_bytes ()
                                                                                                             ^^^^^^^^^^^^^
Error: This expression has type "bytes" but an expression was expected of type
         "string"
|}]
[%%expect.type {|
|}]

(* immediates crosses portability and contention *)
let foo (x : int @ nonportable) (y : int @ contended) =
    let _ @ portable = x in
    let _ @ uncontended = y in
    let _ @ shared = y in
    ()
[%%expect.type {|
val foo : int -> (int @ contended -> unit) @ local
|}]

let foo (x : int @ shared) =
    let _ @ uncontended = x in
    ()
[%%expect.type {|
val foo : int @ shared -> unit
|}]

let foo (x : int @ corrupted) =
    let _ @ uncontended = x in
    ()
[%%expect.type {|
val foo : int @ corrupted -> unit
|}]

(* TESTING immutable array *)
module Iarray = Stdlib_stable.Iarray

let foo (r : int iarray @ contended) = Iarray.get r 42
[%%expect.error {|
Line 1, characters 16-29:
1 | module Iarray = Stdlib_stable.Iarray
                    ^^^^^^^^^^^^^
Error: Unbound module "Stdlib_stable"
|}]
[%%expect.type {|
val foo : int iarray @ contended -> int
|}]

let foo (r @ contended) = Iarray.get r 42
[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (r @ contended) = Iarray.get r 42
                                         ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

(* CR zqian: add portable/uncontended modality and test. *)

(* TESTING corrupted mode *)

(* corrupted and shared are incomparable *)
let foo (x @ corrupted) = (x : @ shared)
[%%expect.error {|
Line 1, characters 27-28:
1 | let foo (x @ corrupted) = (x : @ shared)
                               ^
Error: This value is "corrupted" but is expected to be "shared" or "uncontended".
|}]
[%%expect.type {|
|}]

let foo (x @ shared) = (x : @ corrupted)
[%%expect.error {|
Line 1, characters 24-25:
1 | let foo (x @ shared) = (x : @ corrupted)
                            ^
Error: This value is "shared" but is expected to be "corrupted" or "uncontended".
|}]
[%%expect.type {|
|}]

(* corrupted submodes to contended *)
let foo (x @ corrupted) = (x : @ contended)
[%%expect.type {|
val foo : 'a @ corrupted -> 'a @ contended
|}]

(* uncontended submodes to corrupted *)
let foo (x @ uncontended) = (x : @ corrupted)
[%%expect.type {|
val foo : 'a -> 'a @ corrupted
|}]

(* Writing to a mutable field from a corrupted record succeeds *)
let foo (r @ corrupted) = r.a <- best_bytes ()
[%%expect.type {|
val foo : r @ corrupted -> unit
|}]

(* Reading a mutable field from a corrupted record is rejected *)
let foo (r @ corrupted) = r.a
[%%expect.error {|
Line 1, characters 26-27:
1 | let foo (r @ corrupted) = r.a
                              ^
Error: This value is "corrupted"
       but is expected to be "shared" or "uncontended"
         because its mutable field "a" is being read.
|}]
[%%expect.type {|
|}]

(* Reading an immutable field from a corrupted record is fine *)
let foo (r @ corrupted) = r.b
[%%expect.type {|
val foo : r @ corrupted -> bytes @ corrupted
|}]

(* TESTING corruptible mode *)

(* corruptible and shareable are incomparable *)
let foo (x @ corruptible) = (x : @ shareable)
[%%expect.error {|
Line 1, characters 29-30:
1 | let foo (x @ corruptible) = (x : @ shareable)
                                 ^
Error: This value is "corruptible" but is expected to be "shareable".
|}]
[%%expect.type {|
|}]

let foo (x @ shareable) = (x : @ corruptible)
[%%expect.error {|
Line 1, characters 27-28:
1 | let foo (x @ shareable) = (x : @ corruptible)
                               ^
Error: This value is "shareable" but is expected to be "corruptible".
|}]
[%%expect.type {|
|}]

(* portable submodes to corruptible *)
let foo (x @ portable) = (x : @ corruptible)
[%%expect.type {|
val foo : 'a @ portable -> 'a
|}]

(* corruptible submodes to nonportable *)
let foo (x @ corruptible) = (x : @ nonportable)
[%%expect.type {|
val foo : 'a @ corruptible -> 'a
|}]

(* Closing over a corrupted value yields a corruptible function *)
let foo (x @ corrupted) = (fun () -> x.a <- best_bytes () : @ portable)

[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (x @ corrupted) = (fun () -> x.a <- best_bytes () : @ portable)
                                         ^
Error: This value is "contended"
         because it is used inside the function at line 1, characters 27-57
         which is expected to be "portable".
       However, the highlighted expression is expected to be "corrupted" or "uncontended"
         because its mutable field "a" is being written.
|}]
[%%expect.type {|
|}]

(* A corruptible function closes over corrupted values *)
let foo (x @ contended) = (fun () -> x.a <- best_bytes () : @ corruptible)

[%%expect.error {|
Line 1, characters 37-38:
1 | let foo (x @ contended) = (fun () -> x.a <- best_bytes () : @ corruptible)
                                         ^
Error: This value is "contended"
       but is expected to be "corrupted" or "uncontended"
         because its mutable field "a" is being written.
|}]
[%%expect.type {|
|}]

(* TESTING implication: write implies corrupted *)
let foo (r @ write) = (r : @ corrupted)
[%%expect.type {|
val foo : 'a @ write -> 'a @ write
|}]

(* TESTING implication: writing implies corruptible *)
let foo (f @ writing) = (f : @ corruptible)
[%%expect.type {|
val foo : 'a @ writing -> 'a
|}]

(* Modalities: contention. *)

type 'a uncontended = { uncontended : 'a @@ uncontended }
type 'a shared = { shared : 'a @@ shared }
type 'a corrupted = { corrupted : 'a @@ corrupted }
type 'a contended = { contended : 'a @@ contended }

[%%expect.type {|
type 'a uncontended = { uncontended : 'a; }
type 'a shared = { shared : 'a @@ shared; }
type 'a corrupted = { corrupted : 'a @@ corrupted; }
type 'a contended = { contended : 'a @@ contended; }
|}]

let f (x @ uncontended) = { uncontended = x }

[%%expect.type {|
val f : 'a -> 'a uncontended
|}]

let f (x @ shared) = { uncontended = x }

[%%expect.type {|
val f : 'a @ shared -> 'a uncontended @ shared
|}]

let f (x @ corrupted) = { uncontended = x }

[%%expect.type {|
val f : 'a @ corrupted -> 'a uncontended @ corrupted
|}]

let f (x @ contended) = { uncontended = x }

[%%expect.type {|
val f : 'a @ contended -> 'a uncontended @ contended
|}]

let f (x @ uncontended) = { shared = x }

[%%expect.type {|
val f : 'a -> 'a shared
|}]

let f (x @ shared) = { shared = x }

[%%expect.type {|
val f : 'a @ shared -> 'a shared
|}]

let f (x @ corrupted) = { shared = x }

[%%expect.type {|
val f : 'a @ corrupted -> 'a shared @ corrupted
|}]

let f (x @ contended) = { shared = x }

[%%expect.type {|
val f : 'a @ contended -> 'a shared @ corrupted
|}]

let f (x @ uncontended) = { corrupted = x }

[%%expect.type {|
val f : 'a -> 'a corrupted
|}]

let f (x @ shared) = { corrupted = x }

[%%expect.type {|
val f : 'a @ shared -> 'a corrupted @ shared
|}]

let f (x @ corrupted) = { corrupted = x }

[%%expect.type {|
val f : 'a @ corrupted -> 'a corrupted
|}]

let f (x @ contended) = { corrupted = x }

[%%expect.type {|
val f : 'a @ contended -> 'a corrupted @ shared
|}]

let f (x @ uncontended) = { contended = x }

[%%expect.type {|
val f : 'a -> 'a contended
|}]

let f (x @ shared) = { contended = x }

[%%expect.type {|
val f : 'a @ shared -> 'a contended
|}]

let f (x @ corrupted) = { contended = x }

[%%expect.type {|
val f : 'a @ corrupted -> 'a contended
|}]

let f (x @ contended) = { contended = x }

[%%expect.type {|
val f : 'a @ contended -> 'a contended
|}]

let f { uncontended = x } = (x : @ uncontended)

[%%expect.type {|
val f : 'a uncontended -> 'a
|}]

let f { uncontended = x } = (x : @ shared)

[%%expect.type {|
val f : 'a uncontended -> 'a @ shared
|}]

let f { uncontended = x } = (x : @ corrupted)

[%%expect.type {|
val f : 'a uncontended -> 'a @ corrupted
|}]

let f { uncontended = x } = (x : @ contended)

[%%expect.type {|
val f : 'a uncontended -> 'a @ contended
|}]

let f { shared = x } = (x : @ uncontended)

[%%expect.error {|
Line 1, characters 24-25:
1 | let f { shared = x } = (x : @ uncontended)
                            ^
Error: This value is "shared"
         because it is the field "shared" (with some modality) of the record at line 1, characters 6-20.
       However, the highlighted expression is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let f { shared = x } = (x : @ shared)

[%%expect.type {|
val f : 'a shared -> 'a @ shared
|}]

let f { shared = x } = (x : @ corrupted)

[%%expect.error {|
Line 1, characters 24-25:
1 | let f { shared = x } = (x : @ corrupted)
                            ^
Error: This value is "shared"
         because it is the field "shared" (with some modality) of the record at line 1, characters 6-20.
       However, the highlighted expression is expected to be "corrupted" or "uncontended".
|}]
[%%expect.type {|
|}]

let f { shared = x } = (x : @ contended)

[%%expect.type {|
val f : 'a shared -> 'a @ contended
|}]

let f { corrupted = x } = (x : @ uncontended)

[%%expect.error {|
Line 1, characters 27-28:
1 | let f { corrupted = x } = (x : @ uncontended)
                               ^
Error: This value is "corrupted"
         because it is the field "corrupted" (with some modality) of the record at line 1, characters 6-23.
       However, the highlighted expression is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let f { corrupted = x } = (x : @ shared)

[%%expect.error {|
Line 1, characters 27-28:
1 | let f { corrupted = x } = (x : @ shared)
                               ^
Error: This value is "corrupted"
         because it is the field "corrupted" (with some modality) of the record at line 1, characters 6-23.
       However, the highlighted expression is expected to be "shared" or "uncontended".
|}]
[%%expect.type {|
|}]

let f { corrupted = x } = (x : @ corrupted)

[%%expect.type {|
val f : 'a corrupted -> 'a @ corrupted
|}]

let f { corrupted = x } = (x : @ contended)

[%%expect.type {|
val f : 'a corrupted -> 'a @ contended
|}]

let f { contended = x } = (x : @ uncontended)

[%%expect.error {|
Line 1, characters 27-28:
1 | let f { contended = x } = (x : @ uncontended)
                               ^
Error: This value is "contended"
         because it is the field "contended" (with some modality) of the record at line 1, characters 6-23.
       However, the highlighted expression is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let f { contended = x } = (x : @ shared)

[%%expect.error {|
Line 1, characters 27-28:
1 | let f { contended = x } = (x : @ shared)
                               ^
Error: This value is "contended"
         because it is the field "contended" (with some modality) of the record at line 1, characters 6-23.
       However, the highlighted expression is expected to be "shared" or "uncontended".
|}]
[%%expect.type {|
|}]

let f { contended = x } = (x : @ corrupted)

[%%expect.error {|
Line 1, characters 27-28:
1 | let f { contended = x } = (x : @ corrupted)
                               ^
Error: This value is "contended"
         because it is the field "contended" (with some modality) of the record at line 1, characters 6-23.
       However, the highlighted expression is expected to be "corrupted" or "uncontended".
|}]
[%%expect.type {|
|}]

let f { contended = x } = (x : @ contended)

[%%expect.type {|
val f : 'a contended -> 'a @ contended
|}]

(* Modalities: portability. *)

type 'a nonportable = { nonportable : 'a @@ nonportable }
type 'a shareable = { shareable : 'a @@ shareable }
type 'a corruptible = { corruptible : 'a @@ corruptible }
type 'a portable = { portable : 'a @@ portable }

[%%expect.type {|
type 'a nonportable = { nonportable : 'a; }
type 'a shareable = { shareable : 'a @@ shareable; }
type 'a corruptible = { corruptible : 'a @@ corruptible; }
type 'a portable = { portable : 'a @@ portable; }
|}]

let f (x @ nonportable) = { nonportable = x }

[%%expect.type {|
val f : 'a -> 'a nonportable
|}]

let f (x @ shareable) = { nonportable = x }

[%%expect.type {|
val f : 'a @ shareable -> 'a nonportable
|}]

let f (x @ corruptible) = { nonportable = x }

[%%expect.type {|
val f : 'a @ corruptible -> 'a nonportable
|}]

let f (x @ portable) = { nonportable = x }

[%%expect.type {|
val f : 'a @ portable -> 'a nonportable
|}]

let f (x @ nonportable) = { shareable = x }

[%%expect.error {|
Line 1, characters 40-41:
1 | let f (x @ nonportable) = { shareable = x }
                                            ^
Error: This value is "nonportable"
       but is expected to be "shareable"
         because it is the field "shareable" (with some modality) of the record at line 1, characters 26-43.
|}]
[%%expect.type {|
|}]

let f (x @ shareable) = { shareable = x }

[%%expect.type {|
val f : 'a @ shareable -> 'a shareable
|}]

let f (x @ corruptible) = { shareable = x }

[%%expect.error {|
Line 1, characters 40-41:
1 | let f (x @ corruptible) = { shareable = x }
                                            ^
Error: This value is "corruptible"
       but is expected to be "shareable"
         because it is the field "shareable" (with some modality) of the record at line 1, characters 26-43.
|}]
[%%expect.type {|
|}]

let f (x @ portable) = { shareable = x }

[%%expect.type {|
val f : 'a @ portable -> 'a shareable
|}]

let f (x @ nonportable) = { corruptible = x }

[%%expect.error {|
Line 1, characters 42-43:
1 | let f (x @ nonportable) = { corruptible = x }
                                              ^
Error: This value is "nonportable"
       but is expected to be "corruptible"
         because it is the field "corruptible" (with some modality) of the record at line 1, characters 26-45.
|}]
[%%expect.type {|
|}]

let f (x @ shareable) = { corruptible = x }

[%%expect.error {|
Line 1, characters 40-41:
1 | let f (x @ shareable) = { corruptible = x }
                                            ^
Error: This value is "shareable"
       but is expected to be "corruptible"
         because it is the field "corruptible" (with some modality) of the record at line 1, characters 24-43.
|}]
[%%expect.type {|
|}]

let f (x @ corruptible) = { corruptible = x }

[%%expect.type {|
val f : 'a @ corruptible -> 'a corruptible
|}]

let f (x @ portable) = { corruptible = x }

[%%expect.type {|
val f : 'a @ portable -> 'a corruptible
|}]

let f (x @ nonportable) = { portable = x }

[%%expect.error {|
Line 1, characters 39-40:
1 | let f (x @ nonportable) = { portable = x }
                                           ^
Error: This value is "nonportable"
       but is expected to be "portable"
         because it is the field "portable" (with some modality) of the record at line 1, characters 26-42.
|}]
[%%expect.type {|
|}]

let f (x @ shareable) = { portable = x }

[%%expect.error {|
Line 1, characters 37-38:
1 | let f (x @ shareable) = { portable = x }
                                         ^
Error: This value is "shareable"
       but is expected to be "portable"
         because it is the field "portable" (with some modality) of the record at line 1, characters 24-40.
|}]
[%%expect.type {|
|}]

let f (x @ corruptible) = { portable = x }

[%%expect.error {|
Line 1, characters 39-40:
1 | let f (x @ corruptible) = { portable = x }
                                           ^
Error: This value is "corruptible"
       but is expected to be "portable"
         because it is the field "portable" (with some modality) of the record at line 1, characters 26-42.
|}]
[%%expect.type {|
|}]

let f (x @ portable) = { portable = x }

[%%expect.type {|
val f : 'a @ portable -> 'a portable
|}]

let f { nonportable = x } = (x : @ nonportable)

[%%expect.type {|
val f : 'a nonportable -> 'a
|}]

let f { nonportable = x } = (x : @ shareable)

[%%expect.type {|
val f : 'a nonportable @ shareable -> 'a
|}]

let f { nonportable = x } = (x : @ corruptible)

[%%expect.type {|
val f : 'a nonportable @ corruptible -> 'a
|}]

let f { nonportable = x } = (x : @ portable)

[%%expect.type {|
val f : 'a nonportable @ portable -> 'a
|}]

let f { shareable = x } = (x : @ nonportable)

[%%expect.type {|
val f : 'a shareable -> 'a
|}]

let f { shareable = x } = (x : @ shareable)

[%%expect.type {|
val f : 'a shareable -> 'a
|}]

let f { shareable = x } = (x : @ corruptible)

[%%expect.type {|
val f : 'a shareable @ corruptible -> 'a
|}]

let f { shareable = x } = (x : @ portable)

[%%expect.type {|
val f : 'a shareable @ corruptible -> 'a
|}]

let f { corruptible = x } = (x : @ nonportable)

[%%expect.type {|
val f : 'a corruptible -> 'a
|}]

let f { corruptible = x } = (x : @ shareable)

[%%expect.type {|
val f : 'a corruptible @ shareable -> 'a
|}]

let f { corruptible = x } = (x : @ corruptible)

[%%expect.type {|
val f : 'a corruptible -> 'a
|}]

let f { corruptible = x } = (x : @ portable)

[%%expect.type {|
val f : 'a corruptible @ shareable -> 'a
|}]

let f { portable = x } = (x : @ nonportable)

[%%expect.type {|
val f : 'a portable -> 'a
|}]

let f { portable = x } = (x : @ shareable)

[%%expect.type {|
val f : 'a portable -> 'a
|}]

let f { portable = x } = (x : @ corruptible)

[%%expect.type {|
val f : 'a portable -> 'a
|}]

let f { portable = x } = (x : @ portable)

[%%expect.type {|
val f : 'a portable -> 'a
|}]

(* Modality composition: contention. *)

let f ({ uncontended } @ uncontended) = uncontended

[%%expect.type {|
val f : 'a uncontended -> 'a
|}]

let f ({ uncontended } @ shared) = uncontended

[%%expect.type {|
val f : 'a uncontended @ shared -> 'a @ shared
|}]

let f ({ uncontended } @ corrupted) = uncontended

[%%expect.type {|
val f : 'a uncontended @ corrupted -> 'a @ corrupted
|}]

let f ({ uncontended } @ contended) = uncontended

[%%expect.type {|
val f : 'a uncontended @ contended -> 'a @ contended
|}]

let f ({ shared } @ uncontended) = shared

[%%expect.type {|
val f : 'a shared -> 'a @ shared
|}]

let f ({ shared } @ shared) = shared

[%%expect.type {|
val f : 'a shared @ shared -> 'a @ shared
|}]

let f ({ shared } @ corrupted) = shared

[%%expect.type {|
val f : 'a shared @ corrupted -> 'a @ contended
|}]

let f ({ shared } @ contended) = shared

[%%expect.type {|
val f : 'a shared @ contended -> 'a @ contended
|}]

let f ({ corrupted } @ uncontended) = corrupted

[%%expect.type {|
val f : 'a corrupted -> 'a @ corrupted
|}]

let f ({ corrupted } @ shared) = corrupted

[%%expect.type {|
val f : 'a corrupted @ shared -> 'a @ contended
|}]

let f ({ corrupted } @ corrupted) = corrupted

[%%expect.type {|
val f : 'a corrupted @ corrupted -> 'a @ corrupted
|}]

let f ({ corrupted } @ contended) = corrupted

[%%expect.type {|
val f : 'a corrupted @ contended -> 'a @ contended
|}]

let f ({ contended } @ uncontended) = contended

[%%expect.type {|
val f : 'a contended -> 'a @ contended
|}]

let f ({ contended } @ shared) = contended

[%%expect.type {|
val f : 'a contended @ shared -> 'a @ contended
|}]

let f ({ contended } @ corrupted) = contended

[%%expect.type {|
val f : 'a contended @ corrupted -> 'a @ contended
|}]

let f ({ contended } @ contended) = contended

[%%expect.type {|
val f : 'a contended @ contended -> 'a @ contended
|}]

(* Modality composition: portability.

   Note the return mode gets zapped to nonportable without an annotation. *)

let f ({ nonportable } @ nonportable) = (nonportable : @ nonportable)

[%%expect.type {|
val f : 'a nonportable -> 'a
|}]

let f ({ nonportable } @ shareable) = (nonportable : @ shareable)

[%%expect.type {|
val f : 'a nonportable @ shareable -> 'a
|}]

let f ({ nonportable } @ corruptible) = (nonportable : @ corruptible)

[%%expect.type {|
val f : 'a nonportable @ corruptible -> 'a
|}]

let f ({ nonportable } @ portable) = (nonportable : @ portable)

[%%expect.type {|
val f : 'a nonportable @ portable -> 'a
|}]

let f ({ shareable } @ nonportable) = (shareable : @ shareable)

[%%expect.type {|
val f : 'a shareable -> 'a
|}]

let f ({ shareable } @ shareable) = (shareable : @ shareable)

[%%expect.type {|
val f : 'a shareable @ shareable -> 'a
|}]

let f ({ shareable } @ corruptible) = (shareable : @ portable)

[%%expect.type {|
val f : 'a shareable @ corruptible -> 'a
|}]

let f ({ shareable } @ portable) = (shareable : @ portable)

[%%expect.type {|
val f : 'a shareable @ portable -> 'a
|}]

let f ({ corruptible } @ nonportable) = (corruptible : @ corruptible)

[%%expect.type {|
val f : 'a corruptible -> 'a
|}]

let f ({ corruptible } @ shareable) = (corruptible : @ portable)

[%%expect.type {|
val f : 'a corruptible @ shareable -> 'a
|}]

let f ({ corruptible } @ corruptible) = (corruptible : @ corruptible)

[%%expect.type {|
val f : 'a corruptible @ corruptible -> 'a
|}]

let f ({ corruptible } @ portable) = (corruptible : @ portable)

[%%expect.type {|
val f : 'a corruptible @ portable -> 'a
|}]

let f ({ portable } @ nonportable) = (portable : @ portable)

[%%expect.type {|
val f : 'a portable -> 'a
|}]

let f ({ portable } @ shareable) = (portable : @ portable)

[%%expect.type {|
val f : 'a portable @ shareable -> 'a
|}]

let f ({ portable } @ corruptible) = (portable : @ portable)

[%%expect.type {|
val f : 'a portable @ corruptible -> 'a
|}]

let f ({ portable } @ portable) = (portable : @ portable)

[%%expect.type {|
val f : 'a portable @ portable -> 'a
|}]

(* Mode crossing: contention. *)

let f : type (a : value mod shared). a @ contended -> a @ corrupted =
  fun x -> x

[%%expect.type {|
val f : ('a : value mod shared). 'a @ contended -> 'a @ corrupted
|}]

let f : type (a : value mod corrupted). a @ contended -> a @ shared =
  fun x -> x

[%%expect.type {|
val f : ('a : value mod corrupted). 'a @ contended -> 'a @ shared
|}]

(* Mode crossing: portability. *)

let f : type (a : value mod shareable). a @ corruptible -> a @ portable =
  fun x -> x

[%%expect.type {|
val f : ('a : value mod shareable). 'a @ corruptible -> 'a @ portable
|}]

let f : type (a : value mod corruptible). a @ shareable -> a @ portable =
  fun x -> x

[%%expect.type {|
val f : ('a : value mod corruptible). 'a @ shareable -> 'a @ portable
|}]
