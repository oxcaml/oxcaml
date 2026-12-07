(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* type declarations *)

type t : value non_pointer
[%%expect.type {|
type t : value non_pointer
|}]

type t : immutable_data non_pointer
[%%expect.type {|
type t : immutable_data non_pointer
|}]

type ('a : any non_pointer, 'b : any maybe_separable, 'c : any) t;;
[%%expect.warn {|
Line 1, characters 37-52:
1 | type ('a : any non_pointer, 'b : any maybe_separable, 'c : any) t;;
                                         ^^^^^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "any".
|}]
[%%expect.type {|
type ('a : any non_pointer, 'b : any, 'c : any) t
|}]

type t : value non_pointer & value_maybe_separable & float64
[%%expect.type {|
type t : value non_pointer & value_maybe_separable & float64
|}]

(* Checking non_pointer annotations, based on [typing-layouts-or-null/separability.ml]
   and [typing-jkind-bounds/annots.ml]. Since separability is now a scannable axis,
   these different files are actually testing very similar code paths. *)

(* Annotation on type parameters: *)

type t_maybeptr : any maybe_separable
type t_nonptr : any non_pointer
[%%expect.warn {|
Line 1, characters 22-37:
1 | type t_maybeptr : any maybe_separable
                          ^^^^^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "any".
|}]
[%%expect.type {|
type t_maybeptr : any
type t_nonptr : any non_pointer
|}]

type t_maybeptr_val : value_maybe_separable
type t_nonptr_val : value non_pointer
[%%expect.type {|
type t_maybeptr_val : value_maybe_separable
type t_nonptr_val : value non_pointer
|}]

type ('a : any maybe_separable) accepts_maybeptr
type ('a : any non_pointer) accepts_nonptr
[%%expect.warn {|
Line 1, characters 15-30:
1 | type ('a : any maybe_separable) accepts_maybeptr
                   ^^^^^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "any".
|}]
[%%expect.type {|
type ('a : any) accepts_maybeptr
type ('a : any non_pointer) accepts_nonptr
|}]

type ('a : value_maybe_separable) accepts_maybeptr_val
type ('a : value non_pointer) accepts_nonptr_val
[%%expect.type {|
type ('a : value_maybe_separable) accepts_maybeptr_val
type ('a : value non_pointer) accepts_nonptr_val
|}]

type succeeds = t_maybeptr accepts_maybeptr
type succeeds = t_nonptr accepts_maybeptr
type succeeds = t_maybeptr_val accepts_maybeptr_val
type succeeds = t_nonptr_val accepts_maybeptr_val
[%%expect.type {|
type succeeds = t_maybeptr accepts_maybeptr
type succeeds = t_nonptr accepts_maybeptr
type succeeds = t_maybeptr_val accepts_maybeptr_val
type succeeds = t_nonptr_val accepts_maybeptr_val
|}]

type fails = t_maybeptr accepts_nonptr
[%%expect.error {|
Line 1, characters 13-23:
1 | type fails = t_maybeptr accepts_nonptr
                 ^^^^^^^^^^
Error: This type "t_maybeptr" should be an instance of type
         "('a : any non_pointer)"
       The layout of t_maybeptr is any
         because of the definition of t_maybeptr at line 1, characters 0-37.
       But the layout of t_maybeptr must be a sublayout of any non_pointer
         because of the definition of accepts_nonptr at line 2, characters 0-42.
|}]
[%%expect.type {|
|}]
type succeeds = t_nonptr accepts_nonptr
[%%expect.type {|
type succeeds = t_nonptr accepts_nonptr
|}]

type fails = t_maybeptr_val accepts_nonptr_val
[%%expect.error {|
Line 1, characters 13-27:
1 | type fails = t_maybeptr_val accepts_nonptr_val
                 ^^^^^^^^^^^^^^
Error: This type "t_maybeptr_val" should be an instance of type
         "('a : value non_pointer)"
       The layout of t_maybeptr_val is value_maybe_separable
         because of the definition of t_maybeptr_val at line 1, characters 0-43.
       But the layout of t_maybeptr_val must be a sublayout of
           value non_pointer
         because of the definition of accepts_nonptr_val at line 2, characters 0-48.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]
type succeeds = t_nonptr_val accepts_nonptr_val
[%%expect.type {|
type succeeds = t_nonptr_val accepts_nonptr_val
|}]

type succeeds = t_nonptr_val accepts_nonptr
type fails = t_nonptr accepts_nonptr_val
[%%expect.error {|
Line 2, characters 13-21:
2 | type fails = t_nonptr accepts_nonptr_val
                 ^^^^^^^^
Error: This type "t_nonptr" should be an instance of type
         "('a : value non_pointer)"
       The layout of t_nonptr is any non_pointer
         because of the definition of t_nonptr at line 2, characters 0-31.
       But the layout of t_nonptr must be a value layout
         because of the definition of accepts_nonptr_val at line 2, characters 0-48.
|}]
[%%expect.type {|
type succeeds = t_nonptr_val accepts_nonptr
|}]

(* non_pointer64 *)

type t_nonptr64_val : value non_pointer64

type succeeds = t_nonptr64_val accepts_maybeptr_val
[%%expect.type {|
type t_nonptr64_val : value non_pointer64
type succeeds = t_nonptr64_val accepts_maybeptr_val
|}]

type fails = t_nonptr64_val accepts_nonptr_val
[%%expect.error {|
Line 1, characters 13-27:
1 | type fails = t_nonptr64_val accepts_nonptr_val
                 ^^^^^^^^^^^^^^
Error: This type "t_nonptr64_val" should be an instance of type
         "('a : value non_pointer)"
       The layout of t_nonptr64_val is value non_pointer64
         because of the definition of t_nonptr64_val at line 1, characters 0-41.
       But the layout of t_nonptr64_val must be a sublayout of
           value non_pointer
         because of the definition of accepts_nonptr_val at line 2, characters 0-48.
       Note: The layout of immediate is value non_pointer.
       Note: The layout of immediate64 is value non_pointer64.
|}]
[%%expect.type {|
|}]

type ('a : value non_pointer64) accepts_nonptr64_val

type succeeds = t_nonptr_val accepts_nonptr64_val
type succeeds = t_nonptr64_val accepts_nonptr64_val
[%%expect.type {|
type ('a : value non_pointer64) accepts_nonptr64_val
type succeeds = t_nonptr_val accepts_nonptr64_val
type succeeds = t_nonptr64_val accepts_nonptr64_val
|}]

type fails = t_maybeptr_val accepts_nonptr64_val
[%%expect.error {|
Line 1, characters 13-27:
1 | type fails = t_maybeptr_val accepts_nonptr64_val
                 ^^^^^^^^^^^^^^
Error: This type "t_maybeptr_val" should be an instance of type
         "('a : value non_pointer64)"
       The layout of t_maybeptr_val is value_maybe_separable
         because of the definition of t_maybeptr_val at line 1, characters 0-43.
       But the layout of t_maybeptr_val must be a sublayout of
           value non_pointer64
         because of the definition of accepts_nonptr64_val at line 1, characters 0-52.
       Note: The layout of immediate64 is value non_pointer64.
|}]
[%%expect.type {|
|}]

(* when the layout is not value, the scannable axes should not be relevant *)
type succeeds = float# accepts_maybeptr
type succeeds = float# accepts_nonptr
[%%expect.type {|
type succeeds = float# accepts_maybeptr
type succeeds = float# accepts_nonptr
|}]

(* [int] is in fact [non_pointer], since it is an [immediate] *)
type succeeds = int accepts_nonptr
type succeeds = int accepts_nonptr_val
[%%expect.type {|
type succeeds = int accepts_nonptr
type succeeds = int accepts_nonptr_val
|}]

type fails = string accepts_nonptr_val
[%%expect.error {|
Line 1, characters 13-19:
1 | type fails = string accepts_nonptr_val
                 ^^^^^^
Error: This type "string" should be an instance of type
         "('a : value non_pointer)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of accepts_nonptr_val at line 2, characters 0-48.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type ('a : float64) accepts_float64
type fails = t_nonptr_val accepts_float64
[%%expect.error {|
Line 2, characters 13-25:
2 | type fails = t_nonptr_val accepts_float64
                 ^^^^^^^^^^^^
Error: This type "t_nonptr_val" should be an instance of type "('a : float64)"
       The layout of t_nonptr_val is value non_pointer
         because of the definition of t_nonptr_val at line 2, characters 0-37.
       But the layout of t_nonptr_val must be a sublayout of float64
         because of the definition of accepts_float64 at line 1, characters 0-35.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
type ('a : float64) accepts_float64
|}]

type succeeds = #(t_nonptr * t_maybeptr) accepts_maybeptr
type succeeds = #(t_nonptr * t_maybeptr) accepts_nonptr
type succeeds = #(t_nonptr_val * t_nonptr) accepts_nonptr
type succeeds = #(t_maybeptr_val * t_maybeptr) accepts_nonptr
[%%expect.type {|
type succeeds = #(t_nonptr * t_maybeptr) accepts_maybeptr
type succeeds = #(t_nonptr * t_maybeptr) accepts_nonptr
type succeeds = #(t_nonptr_val * t_nonptr) accepts_nonptr
type succeeds = #(t_maybeptr_val * t_maybeptr) accepts_nonptr
|}]

type succeeds = t_nonptr array
type succeeds = t_nonptr_val array
type fails = t_maybeptr_val array
[%%expect.error {|
Line 3, characters 13-27:
3 | type fails = t_maybeptr_val array
                 ^^^^^^^^^^^^^^
Error: This type "t_maybeptr_val" should be an instance of type
         "('a : any separable)"
       The layout of t_maybeptr_val is value_maybe_separable
         because of the definition of t_maybeptr_val at line 1, characters 0-43.
       But the layout of t_maybeptr_val must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
type succeeds = t_nonptr array
type succeeds = t_nonptr_val array
|}]

(* unboxed records *)

type t_maybeptr_val : value_maybe_separable
type t_nonptr_val : value non_pointer
[%%expect.type {|
type t_maybeptr_val : value_maybe_separable
type t_nonptr_val : value non_pointer
|}]

type fails : value non_pointer = #{ a : t_maybeptr_val }
[%%expect.error {|
Line 1, characters 0-56:
1 | type fails : value non_pointer = #{ a : t_maybeptr_val }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "fails" is value_maybe_separable
         because it is an unboxed record.
       But the layout of type "fails" must be a sublayout of value non_pointer
         because of the annotation on the declaration of the type fails.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]
type succeeds : value non_pointer = #{ a : t_nonptr_val }
[%%expect.type {|
type succeeds = #{ a : t_nonptr_val; }
|}]

type succeeds : value non_pointer & value non_pointer = #{ a : t_nonptr_val; b : t_nonptr_val }
[%%expect.type {|
type succeeds = #{ a : t_nonptr_val; b : t_nonptr_val; }
|}]

(* Annotation on types in functions *)

let f (a : (_ : any non_pointer)) (b : (_ : any maybe_separable)) =
  let _unify_them = [ a; b ] in
  ()
[%%expect.warn {|
Line 1, characters 48-63:
1 | let f (a : (_ : any non_pointer)) (b : (_ : any maybe_separable)) =
                                                    ^^^^^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "any".
|}]
[%%expect.type {|
val f : 'a -> ('a -> unit) @ local
|}]

let f x =
  let g (x : (_ : any non_pointer)) = () in
  g x
[%%expect.type {|
val f : 'a -> unit
|}]

let f (type a : value_maybe_separable) (x : a) =
  let require_np (y : (_ : value non_pointer)) = () in
  require_np y
[%%expect.error {|
Line 3, characters 13-14:
3 |   require_np y
                 ^
Error: Unbound value "y"
|}]
[%%expect.type {|
|}]

let f (type a : float64 maybe_separable) (x : a) =
  let g (x : (_ : float64 non_pointer)) = () in
  g x
[%%expect.warn {|
Line 1, characters 24-39:
1 | let f (type a : float64 maybe_separable) (x : a) =
                            ^^^^^^^^^^^^^^^
Warning 184 [ignored-kind-modifier]: The kind modifier "maybe_separable" has no effect on the kind "float64".

Line 2, characters 26-37:
2 |   let g (x : (_ : float64 non_pointer)) = () in
                              ^^^^^^^^^^^
Warning 184 [ignored-kind-modifier]: The kind modifier "non_pointer" has no effect on the kind "float64".
|}]
[%%expect.type {|
val f : ('a : float64). 'a -> unit
|}]

let f (type a : value non_pointer) (x : a) =
  (* here, y is value_maybe_separable *)
  let g y = () in
  g x
[%%expect.type {|
val f : ('a : value non_pointer). 'a -> unit
|}]

let f (t : (_ : value non_pointer & value)) =
  (* here, x is value_maybe_separable *)
  let g (type a : value non_pointer) (x : a) = () in
  let #(np, v) = t in
  g np
[%%expect.type {|
val f : ('a : value non_pointer) 'b. #('a * 'b) -> unit
|}]

let f (prod : (_ : value non_pointer & value)) =
  let should_promote_snd (type a : value non_pointer) (x : a) = () in
  let #(np, v) = prod in
  should_promote_snd v
[%%expect.type {|
val f : ('a : value non_pointer) ('b : value non_pointer). #('a * 'b) -> unit
|}]

let f (type a1 : value non_pointer) (type a2 : value) (a1 : a1) (a2 : a2) =
  let make_a_product = #(a1, a2) in
  let #(np, v) = make_a_product in
  let g (type b : value non_pointer) (x : b) = () in
  g np
[%%expect.type {|
val f : ('a1 : value non_pointer) 'a2. 'a1 -> ('a2 -> unit) @ local
|}]

let f (type a1 : value non_pointer) (type a2 : value) (a1 : a1) (a2 : a2) =
  let make_a_product = #(a1, a2) in
  let #(np, v) = make_a_product in
  let cant_promote_snd (type a : value non_pointer) (x : a) = () in
  cant_promote_snd v
[%%expect.error {|
Line 5, characters 19-20:
5 |   cant_promote_snd v
                       ^
Error: The value "v" has type "a2" but an expression was expected of type
         "('a : value non_pointer)"
       The layout of a2 is value
         because of the annotation on the abstract type declaration for a2.
       But the layout of a2 must be a sublayout of value non_pointer
         because of the definition of cant_promote_snd at line 4, characters 23-64.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

let f () =
  let pass_np (_ : (_ : any non_pointer)) = () in
  pass_np #1.0
[%%expect.type {|
val f : unit -> unit
|}]

(* or_null interaction: *)

let f (type a : immediate) (x : a) =
  let g (type b : immediate_or_null) (y : b) = () in
  g (This x : a or_null)
[%%expect.type {|
val f : ('a : immediate). 'a -> unit
|}]

let f (x : 'a or_null) =
  let g (type b : immediate) (y : b) = () in
  match x with
  | This y -> g y
  | Null -> ()
[%%expect.type {|
val f : ('a : immediate). 'a or_null -> unit
|}]

let outer (type a : value non_float) (nf : a or_null) =
  let f (x : 'a or_null) =
    let g (type b : value non_pointer) (y : b) = () in
    match x with
    | This y -> g y
    | Null -> ()
  in
  f nf
[%%expect.error {|
Line 8, characters 4-6:
8 |   f nf
        ^^
Error: The value "nf" has type "a or_null" but an expression was expected of type
         "'a or_null"
       The layout of a is value non_float
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be a sublayout of value non_pointer
         because of the definition of g at line 3, characters 10-51.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : immediate_or_null
end = struct
  type t = int or_null
end
[%%expect.type {|
module M : sig type t : immediate_or_null end
|}]

module M : sig
  type t : immediate_or_null & float64
end = struct
  type t = #(int or_null * float#)
end
[%%expect.type {|
module M : sig type t : value_or_null non_pointer & float64 end
|}]

(* modules and module inclusion *)

module M (X : sig type t : any non_pointer end) : sig type t : any end = X
module M (X : sig type t : any end) : sig type t : any non_pointer end = X
[%%expect.error {|
Line 2, characters 73-74:
2 | module M (X : sig type t : any end) : sig type t : any non_pointer end = X
                                                                             ^
Error: Signature mismatch:
       Modules do not match:
         sig type t = X.t end
       is not included in
         sig type t : any non_pointer end
       Type declarations do not match:
         type t = X.t
       is not included in
         type t : any non_pointer
       The layout of the first is any
         because of the definition of t at line 2, characters 18-30.
       But the layout of the first must be a sublayout of any non_pointer
         because of the definition of t at line 2, characters 42-66.
|}]
[%%expect.type {|
module M :
  functor (X : sig type t : any non_pointer end) -> sig type t : any end
|}]

module M1 : sig
  type ('a : value non_pointer) t : value
end = struct
  type ('a : value_maybe_separable) t = t_nonptr_val
end
[%%expect.type {|
module M1 : sig type ('a : value non_pointer) t end
|}]

module FailingTypeParam : sig
  type ('a : value) t : value
end = struct
  type ('a : value non_pointer) t = int
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type ('a : value non_pointer) t = int
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type ('a : value non_pointer) t = int end
       is not included in
         sig type 'a t end
       Type declarations do not match:
         type ('a : value non_pointer) t = int
       is not included in
         type 'a t
       The problem is in the kinds of a parameter:
       The layout of 'a is value
         because of the definition of t at line 2, characters 2-29.
       But the layout of 'a must be a sublayout of value non_pointer
         because of the definition of t at line 4, characters 2-39.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

module FailingTypeDecl : sig
  type ('a : value non_pointer) t : value non_pointer
end = struct
  type ('a : value) t = t_maybeptr_val
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type ('a : value) t = t_maybeptr_val
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = t_maybeptr_val end
       is not included in
         sig type ('a : value non_pointer) t : value non_pointer end
       Type declarations do not match:
         type 'a t = t_maybeptr_val
       is not included in
         type ('a : value non_pointer) t : value non_pointer
       The layout of the first is value_maybe_separable
         because of the definition of t_maybeptr_val at line 1, characters 0-43.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at line 2, characters 2-53.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

external[@layout_poly] id : ('a : any non_pointer). 'a -> 'a = "%identity"
let id' x = id x
[%%expect.type {|
external id : ('a : any non_pointer). 'a -> 'a = "%identity" [@@layout_poly]
val id' : ('a : value_or_null non_pointer). 'a -> 'a
|}]

(* legacy syntax for specifying scannable axes via mod bounds *)

module M : sig
  type t : value non_float
end = struct
  type t : value mod non_float
end
[%%expect.type {|
module M : sig type t : value non_float end
|}]

(* This test demonstrates a change the mod bound syntax gets parsed into
   scannable axes still only make non-modal axes lower (so [mod separable] is a
   no-op, since [immediate] already meant [non_float]). *)

(* CR layouts-scannable: as we deprecate the old syntax, this small collection
   of tests should be removed. *)
module M : sig
  type t : value non_float
end = struct
  type t : immediate mod separable
end
[%%expect.type {|
module M : sig type t : value non_float end
|}]

module M : sig
  type t : immediate
end = struct
  type t : value mod everything non_pointer
end
[%%expect.type {|
module M : sig type t : immediate end
|}]

module M : sig
  type t : immediate64
end = struct
  type t : value mod everything non_pointer64
end
[%%expect.type {|
module M : sig type t : immediate64 end
|}]

module M : sig
  type t : value non_float & value non_float
end = struct
  type t : (value mod non_float) & (value mod non_float)
end
[%%expect.type {|
module M : sig type t : value non_float & value non_float end
|}]

module M : sig
  type t : (value & value) mod non_float (* annotation is ignored *)
end = struct
  type t : (value mod non_float) & value
end
[%%expect.type {|
module M : sig type t : value & value end
|}]

module M : sig
  type t : value non_float
end = struct
  type t : value mod separable mod non_float
end
[%%expect.type {|
module M : sig type t : value non_float end
|}]

(* Multiple mod bounds *)
type ('a : value mod non_pointer) require_non_pointer
[%%expect.type {|
type ('a : value non_pointer) require_non_pointer
|}]

type non_pointer  : value mod non_pointer maybe_separable
type check = non_pointer require_non_pointer
[%%expect.type {|
type non_pointer : value non_pointer
type check = non_pointer require_non_pointer
|}]

type non_pointer : value mod maybe_separable non_pointer
type check = non_pointer require_non_pointer
[%%expect.type {|
type non_pointer : value non_pointer
type check = non_pointer require_non_pointer
|}]

(* Mixed records and mutual recursion edge cases *)

module Equal_layout : sig
  type t : value non_pointer
  type s
  type r = { r : #(t * s) }
end = struct
  type t : value non_pointer
  type s
  type r = { r : #(t * s) }
end
[%%expect.type {|
module Equal_layout :
  sig type t : value non_pointer type s type r = { r : #(t * s); } end
|}]

module Less_layout : sig
  type t : value non_pointer
  type s
  type r = { r : #(t * s) }
end = struct
  type t : value non_pointer
  type s : value non_pointer
  type r = { r : #(t * s) }
end
[%%expect.type {|
module Less_layout :
  sig type t : value non_pointer type s type r = { r : #(t * s); } end
|}]

module Not_le_layout : sig
  type r = { r : #(t * s) }
  and t : value non_pointer
  and s
end = struct
  type r = { r : #(t * s) }
  and t
  and s
end
[%%expect.error {|
Lines 5-9, characters 6-3:
5 | ......struct
6 |   type r = { r : #(t * s) }
7 |   and t
8 |   and s
9 | end
Error: Signature mismatch:
       Modules do not match:
         sig type r = { r : #(t * s); } and t and s end
       is not included in
         sig type r = { r : #(t * s); } and t : value non_pointer and s end
       Type declarations do not match:
         type t
       is not included in
         type t : value non_pointer
       The layout of the first is value
         because of the definition of t at line 7, characters 2-7.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at line 3, characters 2-27.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

(* We only compare record representations up to scannable axes for the inclusion
   check, to support type substitution edge cases.
   See also Note [Ignoring scannable axes in type declaration representations]
   in typing/types.mli
*)

module M : sig
  type t
  (* Because [t := int] only via the substitution below, the compiler doesn't
     realize that [t] is [non_pointer] when computing the type declaration *)
  type r = { t : t; i : int64_u }
end with type t := int = struct
  type r = { t : int ; i : int64_u }
end

(* Then, for this check, the new record declaration technically has a more
   precise representation, but we accept it as we only compare representations
   up to scannable axes.

   This can lead to a unnecessary [caml_modify] in some uncommon cases: see the
   test with a "CR layouts-scannable" in
   testsuite/tests/typing-layouts-caml-modify/non_pointer.ml
*)
type r = M.r = { t : int ; i : int64_u }
[%%expect.type {|
module M : sig type r = { t : int; i : int64_u; } end
type r = M.r = { t : int; i : int64_u; }
|}]
