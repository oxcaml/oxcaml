(* TEST
 flags = " -w +A -strict-sequence";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-products/unused_unboxed_records.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* No "never mutated" warning, as unboxed record fields can't be mutated *)
module Mutable_field_never_mutated : sig end = struct
  type t = #{ mutable a : int }
  let foo x = x.#a
  let _ = foo
end
[%%expect.type {|
module Mutable_field_never_mutated : sig end
|}]

module Used_via_unboxed_export : sig
  type u = #{ a : int; b : int; c : int }
end = struct
  type t = { a : int; b : int; c : int }
  type u = t# = #{ a : int; b : int; c : int }

  let foo () = #{ a = 0; b = 0; c = 0 }
  let bar x = x.#a
  let baz #{ c; _ } = c
  let _ = foo, bar, baz
end
[%%expect.type {|
module Used_via_unboxed_export :
  sig type u = #{ a : int; b : int; c : int; } end
|}]
