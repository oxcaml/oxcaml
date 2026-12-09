(* TEST
 oxpect;
*)

(* All-void constructors without [@immediate_all_void_constructor] are
   represented as blocks. *)

type t = A of unit#
[%%expect.type {|
|}]

type t = A of #(unit# * unit#) | B of int
[%%expect.type {|
|}]

type t : immutable_data with unit# = A of unit#
[%%expect.type {|
|}]

(* Without the attribute, the constructor is a block, so the variant is not
   immediate. *)

type t : immediate = A of unit#
[%%expect.error {|
File "_", line 1, characters 0-31:
Error: The layout of type t is value non_float
         because it's a boxed variant type.
       But the layout of type t must be a sublayout of value non_pointer
         because of the annotation on the declaration of the type t.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

(* Inclusion must not conflate immediate and block all-void constructors. *)

module M : sig
  type t = A of unit#
end = struct
  type t = A of unit# [@immediate_all_void_constructor]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of unit# [@immediate_all_void_constructor] end
       is not included in
         sig type t = A of unit# end
       Type declarations do not match:
         type t = A of unit# [@immediate_all_void_constructor]
       is not included in
         type t = A of unit#
       Constructors do not match:
         A of unit#
       is not the same as:
         A of unit#
       The first is annotated with [@immediate_all_void_constructor] and the second isn't.
       File "<phrase_4>", line 1, characters 2-21: Expected declaration
       File "<phrase_4>", line 3, characters 2-55: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type t = A of unit# [@immediate_all_void_constructor]
end = struct
  type t = A of unit#
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of unit# end
       is not included in
         sig type t = A of unit# [@immediate_all_void_constructor] end
       Type declarations do not match:
         type t = A of unit#
       is not included in
         type t = A of unit# [@immediate_all_void_constructor]
       Constructors do not match:
         A of unit#
       is not the same as:
         A of unit#
       The second is annotated with [@immediate_all_void_constructor] and the first isn't.
       File "<phrase_5>", line 1, characters 2-55: Expected declaration
       File "<phrase_5>", line 3, characters 2-21: Actual declaration
|}]
[%%expect.type {|
|}]

type u = A of unit# [@immediate_all_void_constructor]
type t = u = A of unit#
[%%expect.error {|
File "_", line 1, characters 0-23:
Error: This variant or record definition does not match that of type u
       Constructors do not match:
         A of unit#
       is not the same as:
         A of unit#
       The original is annotated with [@immediate_all_void_constructor] and this isn't.
|}]
[%%expect.type {|
|}]

type u = A of unit#
type t = u = A of unit# [@immediate_all_void_constructor]
[%%expect.error {|
File "_", line 1, characters 0-57:
Error: This variant or record definition does not match that of type u
       Constructors do not match:
         A of unit#
       is not the same as:
         A of unit#
       This is annotated with [@immediate_all_void_constructor] and the original isn't.
|}]
[%%expect.type {|
|}]

(* Agreement on the attribute is fine. *)

module M : sig
  type t = A of unit# [@immediate_all_void_constructor]
end = struct
  type t = A of unit# [@immediate_all_void_constructor]
end
[%%expect.type {|
|}]

module M : sig
  type t = A of unit#
end = struct
  type t = A of unit#
end
[%%expect.type {|
|}]

type u = A of unit# [@immediate_all_void_constructor]
type t = u = A of unit# [@immediate_all_void_constructor]
[%%expect.type {|
|}]

(* Constructor shapes can mismatch before any other inclusion error when the
   layout-mismatched type comes later in a recursive group. *)

module M : sig
  type t = A of v
  and v : value
end = struct
  type t = A of v
  and v = unit#
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of v and v = unit# end
       is not included in
         sig type t = A of v and v end
       Type declarations do not match:
         type t = A of v
       is not included in
         type t = A of v
       Constructors do not match:
         A of v
       is not the same as:
         A of v
       Their internal representations differ:
       This is likely caused by a layout mismatch in a later definition.
       File "<phrase_14>", line 1, characters 2-17: Expected declaration
       File "<phrase_14>", line 4, characters 2-17: Actual declaration
|}]
[%%expect.type {|
|}]

(* Arguments of all-void constructors are Guard in the recursive value check,
   with or without the attribute. *)

type imm = A of unit# [@immediate_all_void_constructor]
let rec x = A (let _ = ref x in #())
[%%expect.type {|
|}]

type blk = A of unit#
let rec x = A (let _ = ref x in #())
[%%expect.type {|
|}]

(* Mode-crossing *)

type imm : immediate = A of unit# [@immediate_all_void_constructor]
let crosses_local (x : imm @ local) = (x : imm @ global)
[%%expect.type {|
|}]

(* We could likely make this cross more if we choose to guarantee it's either
   immediate or statically-allocated. *)
type blk = A of unit#
[%%expect.error {|
File "_", line 1, characters 0-21:
Error: Illegal shadowing of included type blk/2 by blk/3.
File "_", line 1, characters 0-21:
  Type blk/2 came from this include.
File "_", line 1, characters 8-9:
  The value x has no valid type if blk/2 is shadowed.
|}]
let crosses_local (x : blk @ local) = (x : blk @ global)
[%%expect.error {|
File "_", line 1, characters 39-40:
Error: This value is local to the parent region but is expected to be global.
|}]
[%%expect.type {|
|}]

type blk : immutable_data = A of unit#
[%%expect.type {|
|}]
