(* TEST
   flags += " -principal";
   oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/universal_ikinds.ml (expect test),
   with -principal, as the expect tool also runs it: the items of it that reach
   code that no other test in stage 1 reaches, converted to oxpect. *)

(* Tests for universally quantified types *)

(******************************************)

(* Define some utilities for following tests *)

type 'a ignore_type = unit
[%%expect.type {|
type 'a ignore_type = unit
|}]

type ('a, 'b) eq = Eq : ('a, 'a) eq
[%%expect.type {|
type ('a, 'b) eq = Eq : ('a, 'a) eq
|}]
module Abs : sig
  type t
  val eq : (t, unit) eq
end = struct
  type t = unit
  let eq = Eq
end
[%%expect.type {|
module Abs : sig type t val eq : (t, unit) eq end
|}]

(******************************************)

type t : immutable_data with Abs.t = { foo : 'a. (Abs.t * 'a ignore_type) }
[%%expect.error {|
File "_", line 1, characters 0-75:
Error: The kind of type t is immutable_data with Abs.t
         because it's a boxed record type.
       But the kind of type t must be a subkind of immutable_data with Abs.t
         because of the annotation on the declaration of the type t.
|}]
