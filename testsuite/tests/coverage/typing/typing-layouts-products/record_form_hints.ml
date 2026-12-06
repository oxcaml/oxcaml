(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-products/record_form_hints.ml, an expect test. *)

(* Errors about a record form (boxed or unboxed) that a type or a field
   doesn't have suggest the other form when it exists. *)

type unboxed_only = #{ a : int }
[%%expect.type {|
type unboxed_only = #{ a : int; }
|}]
type float_record = { b : float }
[%%expect.type {|
type float_record = { b : float; }
|}]


(* Projecting a field of an unboxed record with [.]. *)
let f x = x.a
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: Unbound record field a
Hint: There is an unboxed record field with this name.
To project an unboxed record field, use .#a instead of .a.
|}]


(* Building a boxed record with a field of an unboxed record. *)
let r = { a = 1 }
[%%expect.error {|
File "_", line 1, characters 10-11:
Error: Unbound record field a
Hint: There is an unboxed record field with this name.
|}]


(* Float records have no unboxed version, so neither have their fields. *)
let f x = x.#b
[%%expect.error {|
File "_", line 1, characters 13-14:
Error: Unbound unboxed record field b
Hint: There is a boxed record field with this name.
Note that float- and [@@unboxed]- records don't get unboxed versions.
|}]


type atomic_record = { mutable c : int [@atomic] }
[%%expect.type {|
type atomic_record = { mutable c : int [@atomic]; }
|}]
type t = atomic_record#
[%%expect.error {|
File "_", line 1, characters 9-23:
Error: The type atomic_record has no unboxed version.
Hint: Records with [@atomic] fields don't get unboxed versions.
|}]


type t = unboxed_only#
[%%expect.error {|
File "_", line 1, characters 9-22:
Error: The type unboxed_only has no unboxed version.
Hint: It is already an unboxed record.
|}]

