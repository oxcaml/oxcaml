(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/unused_private_and_mutable_fields.ml, an expect test. *)

(* The fields of private records can't be used to build values, so they
   are only unused if they are never read. Mutable fields are unused if they
   are never read, mutated or used to build values, and otherwise never read
   if they aren't. *)

module Private : sig
end = struct
  type t = private { a : int }
end
[%%expect.warn {|
File "_", line 2, characters 2-30:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 2, characters 21-28:
Warning 69 [unused-field]: unused record field a.
|}]
[%%expect.type {|
module Private : sig end
|}]


module Mutable_unused : sig
end = struct
  type t = { mutable a : int }
end
[%%expect.warn {|
File "_", line 2, characters 2-30:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 2, characters 13-28:
Warning 69 [unused-field]: unused record field a.
|}]
[%%expect.type {|
module Mutable_unused : sig end
|}]


module Mutable_never_read : sig
  val f : unit -> unit
end = struct
  type t = { mutable a : int }
  let f () = let r = { a = 1 } in r.a <- 2
end
[%%expect.warn {|
File "_", line 3, characters 13-28:
Warning 69 [unused-field]: record field a is never read.
  (However, this field is used to build or mutate values.)
|}]
[%%expect.type {|
module Mutable_never_read : sig val f : unit -> unit end
|}]

