(* TEST
 flags = "-w -181";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-or-null/custom.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type ('a : value) both_attrs : value_or_null =
  Nope | Yep of 'a [@@or_null] [@@or_null_reexport]
[%%expect.error {|
File "_", line 1, characters 0-51:
Error: Invalid [@or_null] declaration:
       it cannot be both [@@or_null] and [@@or_null_reexport].
|}]

type 'a too_many =
  | A
  | B of 'a
  | C
[@@or_null]
[%%expect.error {|
File "_", lines 1-4, characters 0-11:
Error: Invalid [@or_null] declaration: it must have exactly two constructors.
|}]

type multi_arg_payload =
  | A
  | B of int * int
[@@or_null]
[%%expect.error {|
File "_", lines 1-3, characters 0-11:
Error: Invalid [@or_null] declaration:
       each constructor must be nullary or unary.
|}]

type void : void mod everything
[%%expect.type {|
type void : void mod everything
|}]
external void : unit -> void = "%unbox_unit"
[%%expect.type {|
external void : unit -> void = "%unbox_unit"
|}]

type no_nonvoid_payload =
  | A_no_nonvoid
  | B_no_nonvoid of void
[@@or_null]
[%%expect.error {|
File "_", lines 1-3, characters 0-11:
Error: Invalid [@or_null] declaration:
       it must have exactly one null constructor and one payload constructor.
|}]

type two_nonvoid_payloads =
  | A_nonvoid of int
  | B_nonvoid of string
[@@or_null]
[%%expect.error {|
File "_", lines 1-3, characters 0-11:
Error: Invalid [@or_null] declaration:
       it must have exactly one null constructor and one payload constructor.
|}]

type two_nullary =
  | A_nullary
  | B_nullary
[@@or_null]
[%%expect.error {|
File "_", lines 1-3, characters 0-11:
Error: Invalid [@or_null] declaration:
       it must have exactly one null constructor and one payload constructor.
|}]

type bad_rec =
  | Null_bad of void
  | This_bad of bad_wrapper
[@@or_null]
and bad_wrapper = { bw : bad_rec } [@@unboxed]
[%%expect.error {|
File "_", lines 1-3, characters 0-11:
Error: The definition of bad_rec is recursive without boxing:
         bad_rec contains bad_wrapper,
         bad_wrapper contains bad_rec
|}]

type nonportable_payload : value_or_null mod portable =
  | Nonportable_none
  | Nonportable_some of (unit -> unit)
[@@or_null]
[%%expect.error {|
File "_", lines 1-3, characters 0-11:
Error: The kind of type nonportable_payload is 
           value_or_null non_float mod aliased immutable
         because an [@@or_null] type gets the kind of or_null
         applied to its payload type.
       But the kind of type nonportable_payload must be a subkind of 
           value_or_null mod portable
         because of the annotation on the declaration of the type nonportable_payload.
|}]

(* The kind is a subkind of weaker kinds. The declaration below carries no
   kind annotation, so the equations check the computed kind. ['a] staying
   unconstrained in the printed outputs is part of the test: the checker
   could otherwise satisfy the annotations by strengthening the parameter's
   kind. *)
type 'a plain = Plain_some of 'a | Plain_none [@@or_null]
[%%expect.type {|
type 'a plain = Plain_some of 'a | Plain_none [@@or_null]
|}]

type 'a sub_top : value_or_null = 'a plain
[%%expect.type {|
type 'a sub_top = 'a plain
|}]

type 'a sub_portable : value_or_null mod portable with 'a = 'a plain
[%%expect.type {|
type 'a sub_portable = 'a plain
|}]

type ('a, 'b) eq = unit constraint 'a = 'b
[%%expect.type {|
type ('b, 'a) eq = unit constraint 'a = 'b
|}]

module M : sig
  type ('a : value) t : value_or_null =
    | Nope
    | Yep of 'a
  [@@or_null]
end = struct
  type ('a : value) t =
    | Nope
    | Yep of 'a
end
[%%expect.error {|
File "_", lines 5-9, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = Nope | Yep of 'a end
       is not included in
         sig type 'a t = Nope | Yep of 'a [@@or_null] end
       Type declarations do not match:
         type 'a t = Nope | Yep of 'a
       is not included in
         type 'a t = Nope | Yep of 'a [@@or_null]
       Their internal representations differ:
       the second declaration has a constructor represented as a null pointer.
       Hint: add [@@or_null] or [@@or_null_reexport].
       File "<phrase_14>", lines 1-4, characters 2-13: Expected declaration
       File "<phrase_14>", lines 6-8, characters 2-15: Actual declaration
|}]

(* The existential 'v is not known portable. Its bound still restricts t,
   even though P's payload is portable. *)
module Gadt_existential_void_bound : sig
  type ('a : any) t : value_or_null mod portable
end = struct
  type ('a : any) t =
    | N : ('v : void). 'v -> int t
    | P : ('b : value mod portable). 'b -> 'b t
  [@@or_null]
end
[%%expect.error {|
File "_", lines 2-7, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type ('a : any) t =
               N : ('v : void). 'v -> int t
             | P : ('b : value mod portable). 'b -> 'b t [@@or_null]
         end
       is not included in
         sig type ('a : any) t : value_or_null mod portable end
       Type declarations do not match:
         type ('a : any) t =
             N : ('v : void). 'v -> int t
           | P : ('b : value mod portable). 'b -> 'b t [@@or_null]
       is not included in
         type ('a : any) t : value_or_null mod portable
       The kind of the first is value_or_null mod external_ with 'a
         because of the definition of t at file "<phrase_15>", lines 3-6, characters 2-13.
       But the kind of the first must be a subkind of 
           value_or_null mod portable
         because of the definition of t at file "<phrase_15>", line 1, characters 2-48.
       File "<phrase_15>", line 1, characters 2-48: Expected declaration
       File "<phrase_15>", lines 3-6, characters 2-13: Actual declaration
|}]

module Gadt_bad_inclusion : sig
  type _ t = N : int t | P : string -> string t [@@or_null]
end = struct
  type _ t = N : bool t | P : string -> string t [@@or_null]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type _ t = N : bool t | P : string -> string t [@@or_null] end
       is not included in
         sig type _ t = N : int t | P : string -> string t [@@or_null] end
       Type declarations do not match:
         type _ t = N : bool t | P : string -> string t [@@or_null]
       is not included in
         type _ t = N : int t | P : string -> string t [@@or_null]
       Constructors do not match:
         N : bool t
       is not the same as:
         N : int t
       The type bool t is not equal to the type int t
       Type bool is not equal to type int
       File "<phrase_16>", line 1, characters 2-59: Expected declaration
       File "<phrase_16>", line 3, characters 2-60: Actual declaration
|}]
