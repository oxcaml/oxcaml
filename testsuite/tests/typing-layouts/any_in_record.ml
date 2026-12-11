(* TEST
 include stdlib_stable;
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

open Stdlib_stable

type ('a : any) t = { fst : 'a; mutable snd : 'a }
[%%expect.error {|
Line 1, characters 5-18:
1 | open Stdlib_stable
         ^^^^^^^^^^^^^
Error: Unbound module "Stdlib_stable"
|}]
[%%expect.type {|
type ('a : any) t = { fst : 'a; mutable snd : 'a; }
|}]

let fst t = t.fst
[%%expect.type {|
val fst : 'a t -> 'a
|}]

let fst (type a : any) (t : a t) = t.fst
[%%expect.error {|
Line 1, characters 35-40:
1 | let fst (type a : any) (t : a t) = t.fst
                                       ^^^^^
Error: Record element types must have a representable layout.
       The layout of a is any
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be representable
         because it's the type of a field in a record being projected from.
|}]
[%%expect.type {|
|}]

let fst (t : int t) = t.fst
[%%expect.type {|
val fst : int t -> int
|}]

let fst (type a : value) (t : a t) = t.fst
[%%expect.type {|
val fst : 'a t -> 'a
|}]

let fst (t : int64_u t) = t.fst
[%%expect.type {|
val fst : int64_u t -> int64_u
|}]

let fst (t : int64_u t) =
  match t with { fst; _ } -> fst
[%%expect.type {|
val fst : int64_u t -> int64_u
|}]

let fst (type a : bits64) (t : a t) = t.fst
[%%expect.type {|
val fst : ('a : bits64). 'a t -> 'a
|}]

let fst (type a : bits64) (t : a t) =
  match t with { fst; _ } -> fst
[%%expect.type {|
val fst : ('a : bits64). 'a t -> 'a
|}]

let set_snd t a = t.snd <- a
[%%expect.type {|
val set_snd : 'a t -> ('a -> unit) @ local
|}]

let set_snd t (a : int64_u) = t.snd <- a
[%%expect.type {|
val set_snd : int64_u t -> (int64_u -> unit) @ local
|}]

let set_snd (type a : bits64) (t : a t) a = t.snd <- a
[%%expect.type {|
val set_snd : ('a : bits64). 'a t -> 'a -> unit
|}]

let make fst snd = { fst; snd }
[%%expect.type {|
val make : 'a -> ('a -> 'a t) @ local
|}]

let make (fst : int) snd = { fst; snd }
[%%expect.type {|
val make : int -> (int -> int t) @ local
|}]

let make (fst : int) (snd : int) = { fst; snd }
[%%expect.type {|
val make : int -> (int -> int t) @ local
|}]

let make fst snd : int t = { fst; snd }
[%%expect.type {|
val make : int -> (int -> int t) @ local
|}]

let make (type a : value) (fst : a) (snd : a) = { fst; snd }
[%%expect.type {|
val make : 'a -> ('a -> 'a t) @ local
|}]

let make (type a : value) fst snd : a t = { fst; snd }
[%%expect.type {|
val make : 'a -> ('a -> 'a t) @ local
|}]

let make (fst : int64_u) snd = { fst; snd }
[%%expect.type {|
val make : int64_u -> (int64_u -> int64_u t) @ local
|}]

let make (fst : int64_u) (snd : int64_u) = { fst; snd }
[%%expect.type {|
val make : int64_u -> (int64_u -> int64_u t) @ local
|}]

let make (type a : bits64) (fst : a) (snd : a) = { fst; snd }
[%%expect.type {|
val make : ('a : bits64). 'a -> 'a -> 'a t
|}]

external box_int64 : int64_u -> int64 = "%box_int64"
[%%expect.type {|
external box_int64 : int64_u -> int64 = "%box_int64"
|}]

(* Test that typing and genprintval work when the actual type has kind value *)
let test_block_with_values = { fst = 1; snd = 2 } |> Sys.opaque_identity
[%%expect.type {|
val test_block_with_values : int t
|}]

let make_test_block () = { fst = #1L; snd = #2L } |> Sys.opaque_identity
[%%expect.type {|
val make_test_block : unit -> int64_u t
|}]

let test_block = make_test_block ()
[%%expect.type {|
val test_block : int64_u t
|}]

let test_direct =
  (* Check that projecting from a block with an [any] accounts for the layouts
     of all previous fields in the block *)
  test_block.snd |> box_int64
[%%expect.type {|
val test_direct : int64
|}]

let test_via_index =
  (* Check that the same works when accessing through a block index *)
  let idx = ((.snd) : (('a : bits64) t, 'a) idx_mut) |> Sys.opaque_identity in
  Idx_mut.get test_block idx |> box_int64
[%%expect.error {|
Line 4, characters 2-9:
4 |   Idx_mut.get test_block idx |> box_int64
      ^^^^^^^
Error: Unbound module "Idx_mut"

Line 3, characters 6-9:
3 |   let idx = ((.snd) : (('a : bits64) t, 'a) idx_mut) |> Sys.opaque_identity in
          ^^^
Warning 26 [unused-var]: unused variable "idx".
|}]
[%%expect.type {|
|}]

let test_set_direct =
  let t = make_test_block () in
  t.snd <- #42L;
  (t |> Sys.opaque_identity).snd |> box_int64
[%%expect.type {|
val test_set_direct : int64
|}]

let test_set_via_index =
  let t = make_test_block () in
  let idx = ((.snd) : (('a : bits64) t, 'a) idx_mut) |> Sys.opaque_identity in
  Idx_mut.set t idx #42L;
  Idx_mut.get t idx |> box_int64
[%%expect.error {|
Line 4, characters 2-9:
4 |   Idx_mut.set t idx #42L;
      ^^^^^^^
Error: Unbound module "Idx_mut"

Line 2, characters 6-7:
2 |   let t = make_test_block () in
          ^
Warning 26 [unused-var]: unused variable "t".

Line 3, characters 6-9:
3 |   let idx = ((.snd) : (('a : bits64) t, 'a) idx_mut) |> Sys.opaque_identity in
          ^^^
Warning 26 [unused-var]: unused variable "idx".
|}]
[%%expect.type {|
|}]

let test_unboxed_pair_block : #(int64_u * int64_u) t =
  { fst = #(#1L, #2L); snd = #(#3L, #4L) }
|> Sys.opaque_identity
[%%expect.type {|
val test_unboxed_pair_block : #(int64_u * int64_u) t
|}]

let test_unboxed_pair_direct =
  let #(_fst, snd) = test_unboxed_pair_block.snd in snd |> box_int64
[%%expect.type {|
val test_unboxed_pair_direct : int64
|}]

let test_nested_block : int64_u t# t =
  { fst = #{ fst = #1L; snd = #2L }; snd = #{ fst = #3L; snd = #4L } }
|> Sys.opaque_identity
[%%expect.type {|
val test_nested_block : int64_u t# t
|}]

let test_nested_direct =
  test_nested_block.snd.#snd |> box_int64
[%%expect.type {|
val test_nested_direct : int64
|}]

let test_nested_via_index =
  let idx =
    ((.snd.#snd) : (int64_u t# t, int64_u) idx_mut)
    |> Sys.opaque_identity
  in
  Idx_mut.get test_nested_block idx |> box_int64
[%%expect.error {|
Line 6, characters 2-9:
6 |   Idx_mut.get test_nested_block idx |> box_int64
      ^^^^^^^
Error: Unbound module "Idx_mut"

Line 2, characters 6-9:
2 |   let idx =
          ^^^
Warning 26 [unused-var]: unused variable "idx".
|}]
[%%expect.type {|
|}]

(* Test that a record with [any] is never a flat float block *)

module Secret_float : sig
  type 'a pair := 'a t
  type t
  val to_float : t -> float
  val mk_pair : unit -> t pair
end = struct
  type t = float
  let to_float x = x
  let mk_pair () = { fst = 42.0; snd = 99.0 }
end
[%%expect.type {|
module Secret_float :
  sig type t val to_float : t -> float val mk_pair : unit -> t/1 t/2 end
|}]

let test_secret_float =
  let t = Secret_float.mk_pair () in
  let f =
    (* If the record is flat, this will segfault *)
    Secret_float.to_float t.fst
  in
  f
[%%expect.type {|
val test_secret_float : float
|}]

(* [@@unboxed] matches *)

type a : any
type t' = { t : a } [@@unboxed]
let f { t } = t
[%%expect.error {|
Line 3, characters 6-11:
3 | let f { t } = t
          ^^^^^
Error: This expression has type "('a : '_representable_layout_1)"
       but an expression was expected of type "t'"
       The layout of t' is any
         because of the definition of t' at line 2, characters 0-31.
       But the layout of t' must be representable
         because it's the record type used in a projection.
|}]
[%%expect.type {|
type a : any
type t' = { t : a; } [@@unboxed]
|}]

type ('a : any) t_3 = { t : 'a } [@@unboxed]
let f { t } = t
[%%expect.type {|
type ('a : any) t_3 = { t : 'a; } [@@unboxed]
val f : 'a t_3 -> 'a
|}]

(* Projecting a label other than the [any] *)

type ('a : any) t_4 = { i : int ; a : 'a }
let foo t = (.a)
[%%expect.type {|
type ('a : any) t_4 = { i : int; a : 'a; }
val foo : 'a -> ('b t_4, 'b) idx_imm
|}]

(* Matching *)

type ('a : any) t'' = { a : 'a }
let foo { a } = ()
[%%expect.type {|
type ('a : any) t'' = { a : 'a; }
val foo : 'a t'' -> unit
|}]

(* Block indices *)

type ('a : any) r = { t : 'a }
let f = (.t)
[%%expect.type {|
type ('a : any) r = { t : 'a; }
val f : ('a r, 'a) idx_imm
|}]

(* Any errors *)

type a : any
type t_5 = { a : a }
[%%expect.type {|
type a : any
type t_5 = { a : a; }
|}]

let f { a } = ()
[%%expect.error {|
Line 1, characters 6-11:
1 | let f { a } = ()
          ^^^^^
Error: Record element types must have a representable layout.
       The layout of a is any
         because of the definition of a at line 1, characters 0-12.
       But the layout of a must be representable
         because it's the type of a field in a record being projected from.
|}]
[%%expect.type {|
|}]

let i = (.a)
[%%expect.error {|
Line 1, characters 10-11:
1 | let i = (.a)
              ^
Error: Record element types must have a representable layout.
       The layout of a is any
         because of the definition of a at line 1, characters 0-12.
       But the layout of a must be representable
         because it's the type of a field in a record type into which a
         block index (idx_imm or idx_mut) is being created.
|}]
[%%expect.type {|
|}]

let f t = { t with a = assert false }
[%%expect.error {|
Line 1, characters 23-35:
1 | let f t = { t with a = assert false }
                           ^^^^^^^^^^^^
Error: Values of fields must be representable.
       The layout of a is any
         because of the definition of a at line 1, characters 0-12.
       But the layout of a must be representable
         because it's the type of a field involved in a functional update.
|}]
[%%expect.type {|
|}]

let f = { a = assert false }
[%%expect.error {|
Line 1, characters 14-26:
1 | let f = { a = assert false }
                  ^^^^^^^^^^^^
Error: Values of fields must be representable.
       The layout of a is any
         because of the definition of a at line 1, characters 0-12.
       But the layout of a must be representable
         because it's the type of a field being assigned a value.
|}]
[%%expect.type {|
|}]

(* Abstract kinds errors *)

kind_ k
type a : k
type t_6 = { a : a }
[%%expect.type {|
kind_ k
type a : k
type t_6 = { a : a; }
|}]

let f { a } = ()
[%%expect.error {|
Line 1, characters 6-11:
1 | let f { a } = ()
          ^^^^^
Error: Record element types must have a representable layout.
       The kind of a/2 is k
         because of the definition of a at line 2, characters 0-10.
       But the kind of a/2 must be representable
         because it's the type of a field in a record being projected from.
|}]
[%%expect.type {|
|}]

let i = (.a)
[%%expect.error {|
Line 1, characters 10-11:
1 | let i = (.a)
              ^
Error: Record element types must have a representable layout.
       The kind of a/2 is k
         because of the definition of a at line 2, characters 0-10.
       But the kind of a/2 must be representable
         because it's the type of a field in a record type into which a
         block index (idx_imm or idx_mut) is being created.
|}]
[%%expect.type {|
|}]

let f t = { t with a = assert false }
[%%expect.error {|
Line 1, characters 23-35:
1 | let f t = { t with a = assert false }
                           ^^^^^^^^^^^^
Error: Values of fields must be representable.
       The kind of a is k
         because of the definition of a at line 2, characters 0-10.
       But the kind of a must be representable
         because it's the type of a field involved in a functional update.
|}]
[%%expect.type {|
|}]

let f = { a = assert false }
[%%expect.error {|
Line 1, characters 14-26:
1 | let f = { a = assert false }
                  ^^^^^^^^^^^^
Error: Values of fields must be representable.
       The kind of a is k
         because of the definition of a at line 2, characters 0-10.
       But the kind of a must be representable
         because it's the type of a field being assigned a value.
|}]
[%%expect.type {|
|}]

(* CR-soon rtjoa: The below two programs should work *)
module Substitution_mismatch : sig
  type a : any
  type t = { a : a }
end with type a := float# = struct
  type t = { a : float# }
end
[%%expect.error {|
Lines 4-6, characters 28-3:
4 | ............................struct
5 |   type t = { a : float# }
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : float#; } end
       is not included in
         sig type t = { a : float#; } end
       Type declarations do not match:
         type t = { a : float#; }
       is not included in
         type t = { a : float#; }
       Their internal representations differ:
       the first declaration has a fixed representation while the other varies.
|}]
[%%expect.type {|
|}]

module Substitution_mismatch_with_abstract_kinds : sig
  kind_ k
  type a : k
  type t = { a : a }
end with kind_ k := float64 and type a := float# = struct
  type t = { a : float# }
end
let f c { M.a = a } = if c then a else #0.
[%%expect.error {|
Lines 5-7, characters 51-3:
5 | ...................................................struct
6 |   type t = { a : float# }
7 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : float#; } end
       is not included in
         sig type t = { a : float#; } end
       Type declarations do not match:
         type t = { a : float#; }
       is not included in
         type t = { a : float#; }
       Their internal representations differ:
       the first declaration has a fixed representation while the other varies.

Line 8, characters 10-11:
8 | let f c { M.a = a } = if c then a else #0.
              ^
Error: Unbound module "M"
|}]
[%%expect.type {|
|}]

module M : sig
  kind_ k
  type t : k
  type a = A of t
end with kind_ k := void and type t := unit# = struct
  type a = A of unit# [@immediate_all_void_constructor]
end
[%%expect.error {|
Lines 5-7, characters 47-3:
5 | ...............................................struct
6 |   type a = A of unit# [@immediate_all_void_constructor]
7 | end
Error: Signature mismatch:
       Modules do not match:
         sig type a = A of unit# [@immediate_all_void_constructor] end
       is not included in
         sig type a = A of unit# end
       Type declarations do not match:
         type a = A of unit# [@immediate_all_void_constructor]
       is not included in
         type a = A of unit#
       Constructors do not match:
         "A of unit#"
       is not the same as:
         "A of unit#"
       The first has a fixed representation and the second doesn't.
       Hint: Is there a type that has a representable layout in the first
         but has layout any in the second?
|}]
[%%expect.type {|
|}]

(* [@@flatten_floats] *)

type ('a : any) t = { a : 'a }
[@@flatten_floats]
[%%expect.error {|
Lines 1-2, characters 0-18:
1 | type ('a : any) t = { a : 'a }
2 | [@@flatten_floats]
Error: The "[@@flatten_floats]" attribute is only allowed on records with one or more
       non-atomic "float" fields, one or more "float#" fields, and all other fields
       void.
|}]
[%%expect.type {|
|}]

type ('a : any) t = { a : 'a; f : float }
[@@flatten_floats]
[%%expect.error {|
Lines 1-2, characters 0-18:
1 | type ('a : any) t = { a : 'a; f : float }
2 | [@@flatten_floats]
Error: The "[@@flatten_floats]" attribute is only allowed on records with one or more
       non-atomic "float" fields, one or more "float#" fields, and all other fields
       void.
|}]
[%%expect.type {|
|}]

type ('a : any) t = { a : 'a; f : float# }
[@@flatten_floats]
[%%expect.error {|
Lines 1-2, characters 0-18:
1 | type ('a : any) t = { a : 'a; f : float# }
2 | [@@flatten_floats]
Error: The "[@@flatten_floats]" attribute is only allowed on records with one or more
       non-atomic "float" fields, one or more "float#" fields, and all other fields
       void.
|}]
[%%expect.type {|
|}]

(* Projecting / setting / pattern-matching a representable field of a record
   that has an [any] field. Each operation must create a sort variable for the
   non-projected [any]-kinded field so the record's representation can be
   computed. *)

type ('a : any) t2 = { i : int; mutable j : int; a : 'a }
[%%expect.type {|
type ('a : any) t2 = { i : int; mutable j : int; a : 'a; }
|}]

let project_int (t : _ t2) = t.i
[%%expect.type {|
val project_int : 'a t2 -> int
|}]

let set_int (t : _ t2) = t.j <- 0
[%%expect.type {|
val set_int : 'a t2 -> unit
|}]

let pat_int (t : _ t2) = match t with { i; _ } -> i
[%%expect.type {|
val pat_int : 'a t2 -> int
|}]

let project_int_via_index (t : _ t2) =
  let idx = ((.i) : (('a : any) t2, int) idx_imm) in
  Idx_imm.get t idx
[%%expect.error {|
Line 3, characters 2-9:
3 |   Idx_imm.get t idx
      ^^^^^^^
Error: Unbound module "Idx_imm"

Line 2, characters 6-9:
2 |   let idx = ((.i) : (('a : any) t2, int) idx_imm) in
          ^^^
Warning 26 [unused-var]: unused variable "idx".
|}]
[%%expect.type {|
|}]

(* A record field abstracted as [any] is printed as <abstr> as we can't tell its
   sort. *)

type ('a : any) r = { id : int; value : 'a }
module M : sig
  type t : any
  val x : t r
end = struct
  type t = string
  let x = { id = 0; value = "s" }
end
[%%expect.type {|
type ('a : any) r = { id : int; value : 'a; }
module M : sig type t : any val x : t r end
|}]

let z = M.x
[%%expect.type {|
val z : M.t r
|}]

(* When the field's sort is visible, the record prints as usual *)
let w = { id = 1; value = "visible" }
[%%expect.type {|
val w : string r
|}]

(* Functional updates that change the representation *)

type ('a : any) fu = { a : 'a; i : int }
[%%expect.type {|
type ('a : any) fu = { a : 'a; i : int; }
|}]

let f (r : int fu) = { r with a = #2.5 }
[%%expect.type {|
val f : int fu -> float# fu
|}]

let f (r : 'a fu) = { r with a = "hi" }
[%%expect.type {|
val f : 'a fu -> string fu
|}]

(* The original record isn't representable *)
let bad (type a : any) (r : a fu) = { r with a = "hi" }
[%%expect.error {|
Line 1, characters 38-39:
1 | let bad (type a : any) (r : a fu) = { r with a = "hi" }
                                          ^
Error: Record element types must have a representable layout.
       The layout of a is any
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be representable
         because it's the type of a field involved in a functional update.
|}]
[%%expect.type {|
|}]
