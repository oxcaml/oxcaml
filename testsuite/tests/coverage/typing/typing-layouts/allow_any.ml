(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/allow_any.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let use_as_value : ('a : value) -> 'a = fun x -> x
[%%expect.type {|
val use_as_value : 'a -> 'a
|}]
let use_uncontended : 'a @ uncontended -> 'a = fun x -> x
[%%expect.type {|
val use_uncontended : 'a -> 'a
|}]

(* Baseline: if the jkind doesn't match, we should get an error. *)
type t : value mod contended = { mutable contents : string }
[%%expect.error {|
File "_", line 1, characters 0-60:
Error: This type definition does not satisfy its kind annotation
         value mod contended,
       because mutable fields are not mod contended.
|}]

(* If we set the attribute but *don't* get a kind mismatch, we ought to be fine *)
type t : value mod many portable = string
[@@unsafe_allow_any_mode_crossing]
[%%expect.error {|
File "_", line 1, characters 0-34:
Error: [@@unsafe_allow_any_mode_crossing] is not allowed on this kind of type declaration.
       Only records, unboxed products, and variants are supported.
|}]

(* Non-abstract types in signatures should work as long as they specify the attribute *)
module M : sig
  type t1 : value mod contended = { mutable contents : string }
  [@@unsafe_allow_any_mode_crossing]

  type t2 : value mod contended = private { mutable contents : string }
  [@@unsafe_allow_any_mode_crossing]

  type t3 : value mod contended =
    | Immut of string
    | Mut of { mutable contents : string }
  [@@unsafe_allow_any_mode_crossing]
end = struct
  type t1 : value mod contended = { mutable contents : string }
  [@@unsafe_allow_any_mode_crossing]

  type t2 : value mod contended = { mutable contents : string }
  [@@unsafe_allow_any_mode_crossing]

  type t3 : value mod contended =
    | Immut of string
    | Mut of { mutable contents : string }
  [@@unsafe_allow_any_mode_crossing]

  let f1 (x : t1 @ contended) = use_uncontended x
  let f2 (x : t2 @ contended) = use_uncontended x
  let f3 (x : t3 @ contended) = use_uncontended x
end
[%%expect.type {|
module M :
  sig
    type t1 : value non_float mod contended = { mutable contents : string; }
    [@@unsafe_allow_any_mode_crossing]
    type t2
      : value non_float mod contended = private {
      mutable contents : string;
    }
    [@@unsafe_allow_any_mode_crossing]
    type t3
      : value non_float mod contended =
        Immut of string
      | Mut of { mutable contents : string; }
    [@@unsafe_allow_any_mode_crossing]
  end
|}]

module type S = sig
  type t : value mod contended = { mutable x : int } [@@unsafe_allow_any_mode_crossing]
end
[%%expect.type {|
module type S =
  sig
    type t : value non_float mod contended = { mutable x : int; }
    [@@unsafe_allow_any_mode_crossing]
  end
|}]

module M = struct
    type t = { mutable x : int }
end
[%%expect.type {|
module M : sig type t = { mutable x : int; } end
|}]

module _ = (M : S)
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: Signature mismatch:
       Modules do not match:
         sig type t = M.t = { mutable x : int; } end
       is not included in
         S
       Type declarations do not match:
         type t = M.t = { mutable x : int; }
       is not included in
         type t : value non_float mod contended = { mutable x : int; }
       [@@unsafe_allow_any_mode_crossing]
       They have different unsafe mode crossing behavior:
       the second has [@@unsafe_allow_any_mode_crossing], but the first does not
       File "<phrase_5>", line 1, characters 2-87: Expected declaration
       File "<phrase_6>", line 1, characters 4-32: Actual declaration
|}]

module type S2 = S with type t = M.t
[%%expect.error {|
File "_", line 1, characters 24-36:
Error: This variant or record definition does not match that of type M.t
       They have different unsafe mode crossing behavior:
       this has [@@unsafe_allow_any_mode_crossing], but the original does not
|}]

type ('a, 'b) arity_2 : immutable_data with 'b = { x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type ('a, 'b) arity_2 : immutable_data with 'b = { x : 'a; }
[@@unsafe_allow_any_mode_crossing]
|}]

type ('a, 'b) bad_reexport_2 : immutable_data with 'a = ('a, 'b) arity_2 = { x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.error {|
File "_", line 1, characters 0-34:
Error: This variant or record definition does not match that of type
         ('a, 'b) arity_2
       They have different unsafe mode crossing behavior:
       Both specify [@@unsafe_allow_any_mode_crossing], but their bounds are not equal
         the original has: mod forkable unyielding many stateless immutable
         portable contended with 'b
         but this has: mod forkable unyielding many stateless immutable
         portable contended with 'a
|}]

type 'a unsafe_saturated : value mod shared with 'a = { mutable x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type 'a unsafe_saturated
  : value non_float mod shared with 'a = {
  mutable x : 'a;
}
[@@unsafe_allow_any_mode_crossing]
|}]

type 'a unsafe_saturated_reexport
  : value mod shared with 'a @@ corrupted = 'a unsafe_saturated = { mutable x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type 'a unsafe_saturated_reexport
  : value non_float mod shared with 'a =
  'a unsafe_saturated = {
  mutable x : 'a;
}
[@@unsafe_allow_any_mode_crossing]
|}]

type ('a : value mod shared) unsafe_parameter_saturated
  : immutable_data with 'a = { mutable x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type ('a : value mod shared) unsafe_parameter_saturated
  : immutable_data with 'a = {
  mutable x : 'a;
}
[@@unsafe_allow_any_mode_crossing]
|}]

type ('a : value mod shared) unsafe_parameter_saturated_reexport
  : immutable_data with 'a @@ shared = 'a unsafe_parameter_saturated =
  { mutable x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type ('a : value mod shared) unsafe_parameter_saturated_reexport
  : immutable_data with 'a @@ shared =
  'a unsafe_parameter_saturated = {
  mutable x : 'a;
}
[@@unsafe_allow_any_mode_crossing]
|}]

type 'a unsafe_externality_saturated
  : value mod shared with 'a @@ external64 = { mutable x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type 'a unsafe_externality_saturated
  : value non_float mod shared with 'a = {
  mutable x : 'a;
}
[@@unsafe_allow_any_mode_crossing]
|}]

type 'a unsafe_externality_saturated_reexport
  : value mod shared with 'a = 'a unsafe_externality_saturated = { mutable x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type 'a unsafe_externality_saturated_reexport
  : value non_float mod shared with 'a =
  'a unsafe_externality_saturated = {
  mutable x : 'a;
}
[@@unsafe_allow_any_mode_crossing]
|}]

type 'a unsafe_shared : immutable_data with 'a @@ shared = { x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.type {|
type 'a unsafe_shared : immutable_data with 'a @@ shared = { x : 'a; }
[@@unsafe_allow_any_mode_crossing]
|}]

type 'a unsafe_corrupted
  : immutable_data with 'a @@ corrupted = 'a unsafe_shared = { x : 'a }
[@@unsafe_allow_any_mode_crossing]
[%%expect.error {|
File "_", lines 1-2, characters 0-34:
Error: This variant or record definition does not match that of type
         'a unsafe_shared
       They have different unsafe mode crossing behavior:
       Both specify [@@unsafe_allow_any_mode_crossing], but their bounds are not equal
         the original has: mod forkable unyielding many stateless immutable
         portable contended with 'a @@ shared
         but this has: mod forkable unyielding many stateless immutable
         portable contended with 'a @@ corrupted
|}]
