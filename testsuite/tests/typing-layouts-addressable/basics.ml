(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(**** Basic addressable kinds and printing ****)

type t8 : bits8 addressable
[%%expect.type {|
type t8 : bits8 addressable
|}]

type t : any addressable
[%%expect.type {|
type t : any addressable
|}]

type t : (bits8 & bits16) addressable
[%%expect.type {|
type t : (bits8 & bits16) addressable
|}]

type t : bits8 addressable & bits16
[%%expect.type {|
type t : bits8 addressable & bits16
|}]

type t : void addressable
[%%expect.type {|
type t : void addressable
|}]

type t : float64 addressable
[%%expect.type {|
type t : float64 addressable
|}]

(**** Applying [addressable] to an already-addressable kind is redundant ****)

type t : value addressable
[%%expect.warn {|
Line 1, characters 15-26:
1 | type t : value addressable
                   ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value".
|}]
[%%expect.type {|
type t
|}]

type t : bits64 addressable
[%%expect.warn {|
Line 1, characters 16-27:
1 | type t : bits64 addressable
                    ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64".
|}]
[%%expect.type {|
type t : bits64
|}]

type t : (bits64 & word) addressable
[%%expect.warn {|
Line 1, characters 25-36:
1 | type t : (bits64 & word) addressable
                             ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64 & word".
|}]
[%%expect.type {|
type t : bits64 & word
|}]

type t : bits8 addressable addressable
[%%expect.warn {|
Line 1, characters 27-38:
1 | type t : bits8 addressable addressable
                               ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable".
|}]
[%%expect.type {|
type t : bits8 addressable
|}]

type t : (bits8 addressable & bits16 addressable) addressable
[%%expect.warn {|
Line 1, characters 50-61:
1 | type t : (bits8 addressable & bits16 addressable) addressable
                                                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & bits16 addressable".
|}]
[%%expect.type {|
type t : bits8 addressable & bits16 addressable
|}]

type t : (any mod portable) addressable addressable
[%%expect.warn {|
Line 1, characters 40-51:
1 | type t : (any mod portable) addressable addressable
                                            ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "(any mod portable) addressable".
|}]
[%%expect.type {|
type t : any addressable mod portable
|}]

(* Mod bounds print after the addressable operator *)
type t : bits8 addressable mod portable
[%%expect.type {|
type t : bits8 addressable mod portable
|}]

type t : any addressable mod portable
[%%expect.type {|
type t : any addressable mod portable
|}]

type t : (bits8 & bits16) addressable mod portable
[%%expect.type {|
type t : (bits8 & bits16) addressable mod portable
|}]

(**** Equalities: [k addressable = k] for addressable [k] ****)

module M : sig
  type t : bits64 addressable
end = struct
  type t : bits64
end
[%%expect.warn {|
Line 2, characters 18-29:
2 |   type t : bits64 addressable
                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64".
|}]
[%%expect.type {|
module M : sig type t : bits64 end
|}]

module M : sig
  type t : bits64
end = struct
  type t : bits64 addressable
end
[%%expect.warn {|
Line 4, characters 18-29:
4 |   type t : bits64 addressable
                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64".
|}]
[%%expect.type {|
module M : sig type t : bits64 end
|}]

module M : sig
  type t : value addressable
end = struct
  type t = string
end
[%%expect.warn {|
Line 2, characters 17-28:
2 |   type t : value addressable
                     ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value".
|}]
[%%expect.type {|
module M : sig type t end
|}]

module M : sig
  type t : word addressable
end = struct
  type t : word
end
[%%expect.warn {|
Line 2, characters 16-27:
2 |   type t : word addressable
                    ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "word".
|}]
[%%expect.type {|
module M : sig type t : word end
|}]

module M : sig
  type t : vec128 addressable
end = struct
  type t : vec128
end
[%%expect.warn {|
Line 2, characters 18-29:
2 |   type t : vec128 addressable
                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "vec128".
|}]
[%%expect.type {|
module M : sig type t : vec128 end
|}]

module M : sig
  type t : (bits64 & word) addressable
end = struct
  type t : bits64 & word
end
[%%expect.warn {|
Line 2, characters 27-38:
2 |   type t : (bits64 & word) addressable
                               ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64 & word".
|}]
[%%expect.type {|
module M : sig type t : bits64 & word end
|}]

(* A product all of whose components are made addressable is addressable *)
module M : sig
  type t : (bits8 addressable & bits16 addressable) addressable
end = struct
  type t : bits8 addressable & bits16 addressable
end
[%%expect.warn {|
Line 2, characters 52-63:
2 |   type t : (bits8 addressable & bits16 addressable) addressable
                                                        ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & bits16 addressable".
|}]
[%%expect.type {|
module M : sig type t : bits8 addressable & bits16 addressable end
|}]

module M : sig
  type t : bits8 addressable & bits16 addressable
end = struct
  type t : (bits8 addressable & bits16 addressable) addressable
end
[%%expect.warn {|
Line 4, characters 52-63:
4 |   type t : (bits8 addressable & bits16 addressable) addressable
                                                        ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & bits16 addressable".
|}]
[%%expect.type {|
module M : sig type t : bits8 addressable & bits16 addressable end
|}]

(* ... also with a mix of intrinsically and made addressable components *)
module M : sig
  type t : (bits8 addressable & word) addressable
end = struct
  type t : bits8 addressable & word
end
[%%expect.warn {|
Line 2, characters 38-49:
2 |   type t : (bits8 addressable & word) addressable
                                          ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & word".
|}]
[%%expect.type {|
module M : sig type t : bits8 addressable & word end
|}]

(**** Inequalities: [k addressable] and [k] are incomparable for
      unaddressable [k] ****)

module M : sig
  type t : bits8 addressable
end = struct
  type t : bits8
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : bits8
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : bits8 end
       is not included in
         sig type t : bits8 addressable end
       Type declarations do not match:
         type t : bits8
       is not included in
         type t : bits8 addressable
       The layout of the first is bits8
         because of the definition of t at line 4, characters 2-16.
       But the layout of the first must be a sublayout of bits8 addressable
         because of the definition of t at line 2, characters 2-28.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : bits8
end = struct
  type t : bits8 addressable
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : bits8 addressable
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : bits8 addressable end
       is not included in
         sig type t : bits8 end
       Type declarations do not match:
         type t : bits8 addressable
       is not included in
         type t : bits8
       The layout of the first is bits8 addressable
         because of the definition of t at line 4, characters 2-28.
       But the layout of the first must be a sublayout of bits8
         because of the definition of t at line 2, characters 2-16.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : float64 addressable
end = struct
  type t : float64
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : float64
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : float64 end
       is not included in
         sig type t : float64 addressable end
       Type declarations do not match:
         type t : float64
       is not included in
         type t : float64 addressable
       The layout of the first is float64
         because of the definition of t at line 4, characters 2-18.
       But the layout of the first must be a sublayout of float64 addressable
         because of the definition of t at line 2, characters 2-30.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : void
end = struct
  type t : void addressable
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : void addressable
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : void addressable end
       is not included in
         sig type t : void end
       Type declarations do not match:
         type t : void addressable
       is not included in
         type t : void
       The layout of the first is void addressable
         because of the definition of t at line 4, characters 2-27.
       But the layout of the first must be a sublayout of void
         because of the definition of t at line 2, characters 2-15.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : untagged_immediate addressable
end = struct
  type t : untagged_immediate
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : untagged_immediate
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : untagged_immediate end
       is not included in
         sig type t : untagged_immediate addressable end
       Type declarations do not match:
         type t : untagged_immediate
       is not included in
         type t : untagged_immediate addressable
       The layout of the first is untagged_immediate
         because of the definition of t at line 4, characters 2-29.
       But the layout of the first must be a sublayout of
           untagged_immediate addressable
         because of the definition of t at line 2, characters 2-41.
|}]
[%%expect.type {|
|}]

(* Mismatches under [addressable] are seen *)
module M : sig
  type t : bits16 addressable
end = struct
  type t : bits8 addressable
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : bits8 addressable
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : bits8 addressable end
       is not included in
         sig type t : bits16 addressable end
       Type declarations do not match:
         type t : bits8 addressable
       is not included in
         type t : bits16 addressable
       The layout of the first is bits8 addressable
         because of the definition of t at line 4, characters 2-28.
       But the layout of the first must be a sublayout of bits16 addressable
         because of the definition of t at line 2, characters 2-29.
|}]
[%%expect.type {|
|}]

(**** Test [Jkind.equate] by unifying univars ****)

type pa = { f : ('a : bits8 addressable). 'a -> 'a }
type pb = { f : ('b : bits8 addressable). 'b -> 'b }
let ok (x : pa) : pb = { f = x.f }
[%%expect.type {|
type pa = { f : ('a : bits8 addressable). 'a -> 'a; }
type pb = { f : ('b : bits8 addressable). 'b -> 'b; }
val ok : pa -> pb
|}]

type pc = { f : ('c : bits16 addressable). 'c -> 'c }
let bad (x : pa) : pc = { f = x.f }
[%%expect.error {|
Line 2, characters 30-33:
2 | let bad (x : pa) : pc = { f = x.f }
                                  ^^^
Error: The field access "x.f" has type "'a -> 'a"
       but an expression was expected of type "'b -> 'b"
       The layout of 'a is bits16 addressable
         because of the definition of pc at line 1, characters 0-53.
       But the layout of 'a must overlap with bits8 addressable
         because of the definition of pa at line 1, characters 0-52.
|}]
[%%expect.type {|
type pc = { f : ('c : bits16 addressable). 'c -> 'c; }
|}]

type pd = { f : ('d : bits8). 'd -> 'd }
let bad (x : pa) : pd = { f = x.f }
[%%expect.error {|
Line 2, characters 30-33:
2 | let bad (x : pa) : pd = { f = x.f }
                                  ^^^
Error: The field access "x.f" has type "'a -> 'a"
       but an expression was expected of type "'b -> 'b"
       The layout of 'a is bits8
         because of the definition of pd at line 1, characters 0-40.
       But the layout of 'a must overlap with bits8 addressable
         because of the definition of pa at line 1, characters 0-52.
|}]
[%%expect.type {|
type pd = { f : ('d : bits8). 'd -> 'd; }
|}]

let bad (x : pd) : pa = { f = x.f }
[%%expect.error {|
Line 1, characters 30-33:
1 | let bad (x : pd) : pa = { f = x.f }
                                  ^^^
Error: The field access "x.f" has type "'a -> 'a"
       but an expression was expected of type "'b -> 'b"
       The layout of 'a is bits8 addressable
         because of the definition of pa at line 1, characters 0-52.
       But the layout of 'a must overlap with bits8
         because of the definition of pd at line 1, characters 0-40.
|}]
[%%expect.type {|
|}]

(**** [any addressable] is a superkind of exactly the addressable kinds ****)

type ('a : any addressable) req
[%%expect.type {|
type ('a : any addressable) req
|}]

type ok = string req
[%%expect.type {|
type ok = string req
|}]

type t64 : bits64
type ok = t64 req
[%%expect.type {|
type t64 : bits64
type ok = t64 req
|}]

type ok = t8 req
[%%expect.type {|
type ok = t8 req
|}]

type ok = int64_u req
[%%expect.type {|
type ok = int64_u req
|}]

(* An unboxed product is addressable iff all of its components are *)
type ok = #(int64_u * string) req
[%%expect.type {|
type ok = #(int64_u * string) req
|}]

type bad = #(float# * string) req
[%%expect.error {|
Line 1, characters 11-29:
1 | type bad = #(float# * string) req
               ^^^^^^^^^^^^^^^^^^
Error: This type "#(float# * string)" should be an instance of type
         "('a : any addressable)"
       The layout of #(float# * string) is float64 & value non_float
         because it is an unboxed tuple.
       But the layout of #(float# * string) must be a sublayout of
           any addressable
         because of the definition of req at line 1, characters 0-31.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type tb8 : bits8
type bad = tb8 req
[%%expect.error {|
Line 2, characters 11-14:
2 | type bad = tb8 req
               ^^^
Error: This type "tb8" should be an instance of type "('a : any addressable)"
       The layout of tb8 is bits8
         because of the definition of tb8 at line 1, characters 0-16.
       But the layout of tb8 must be a sublayout of any addressable
         because of the definition of req at line 1, characters 0-31.
|}]
[%%expect.type {|
type tb8 : bits8
|}]

type tf : float64
type bad = tf req
[%%expect.error {|
Line 2, characters 11-13:
2 | type bad = tf req
               ^^
Error: This type "tf" should be an instance of type "('a : any addressable)"
       The layout of tf is float64
         because of the definition of tf at line 1, characters 0-17.
       But the layout of tf must be a sublayout of any addressable
         because of the definition of req at line 1, characters 0-31.
|}]
[%%expect.type {|
type tf : float64
|}]

type tany : any
type bad = tany req
[%%expect.error {|
Line 2, characters 11-15:
2 | type bad = tany req
               ^^^^
Error: This type "tany" should be an instance of type "('a : any addressable)"
       The layout of tany is any
         because of the definition of tany at line 1, characters 0-15.
       But the layout of tany must be a sublayout of any addressable
         because of the definition of req at line 1, characters 0-31.
|}]
[%%expect.type {|
type tany : any
|}]

type tv : void
type bad = tv req
[%%expect.error {|
Line 2, characters 11-13:
2 | type bad = tv req
               ^^
Error: This type "tv" should be an instance of type "('a : any addressable)"
       The layout of tv is void
         because of the definition of tv at line 1, characters 0-14.
       But the layout of tv must be a sublayout of any addressable
         because of the definition of req at line 1, characters 0-31.
|}]
[%%expect.type {|
type tv : void
|}]

module M : sig
  type t : any addressable
end = struct
  type t : bits64
end
[%%expect.type {|
module M : sig type t : any addressable end
|}]

module M : sig
  type t : any addressable
end = struct
  type t : bits8
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : bits8
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : bits8 end
       is not included in
         sig type t : any addressable end
       Type declarations do not match:
         type t : bits8
       is not included in
         type t : any addressable
       The layout of the first is bits8
         because of the definition of t at line 4, characters 2-16.
       But the layout of the first must be a sublayout of any addressable
         because of the definition of t at line 2, characters 2-26.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : any addressable
end = struct
  type t : any
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : any
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : any end
       is not included in
         sig type t : any addressable end
       Type declarations do not match:
         type t : any
       is not included in
         type t : any addressable
       The layout of the first is any
         because of the definition of t at line 4, characters 2-14.
       But the layout of the first must be a sublayout of any addressable
         because of the definition of t at line 2, characters 2-26.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : any
end = struct
  type t : any addressable
end
[%%expect.type {|
module M : sig type t : any end
|}]

(**** Addressability does not distribute through products ****)

module M : sig
  type t : bits8 addressable & bits8 addressable
end = struct
  type t : (bits8 & bits8) addressable
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : (bits8 & bits8) addressable
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : (bits8 & bits8) addressable end
       is not included in
         sig type t : bits8 addressable & bits8 addressable end
       Type declarations do not match:
         type t : (bits8 & bits8) addressable
       is not included in
         type t : bits8 addressable & bits8 addressable
       The layout of the first is (bits8 & bits8) addressable
         because of the definition of t at line 4, characters 2-38.
       But the layout of the first must be a sublayout of
           bits8 addressable & bits8 addressable
         because of the definition of t at line 2, characters 2-48.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : (bits8 & bits8) addressable
end = struct
  type t : bits8 addressable & bits8 addressable
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : bits8 addressable & bits8 addressable
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : bits8 addressable & bits8 addressable end
       is not included in
         sig type t : (bits8 & bits8) addressable end
       Type declarations do not match:
         type t : bits8 addressable & bits8 addressable
       is not included in
         type t : (bits8 & bits8) addressable
       The layout of the first is bits8 addressable & bits8 addressable
         because of the definition of t at line 4, characters 2-48.
       But the layout of the first must be a sublayout of
           (bits8 & bits8) addressable
         because of the definition of t at line 2, characters 2-38.
|}]
[%%expect.type {|
|}]

(**** Representability: addressability does not change the representation of
      a type outside of a block ****)

let f (x : t8) = x
[%%expect.type {|
val f : t8 -> t8
|}]

let g (x : t8) (y : string) = y
[%%expect.type {|
val g : t8 -> string -> string
|}]

type r : bits8 addressable & bits64 = #{ a : t8; b : int64_u }
[%%expect.type {|
type r = #{ a : t8; b : int64_u; }
|}]

let proj (#{ a; b = _ } : r) = a
[%%expect.type {|
val proj : r -> t8
|}]

(* [any addressable] is still unrepresentable *)
let f (type a : any addressable) (x : a) = x
[%%expect.error {|
Line 1, characters 33-40:
1 | let f (type a : any addressable) (x : a) = x
                                     ^^^^^^^
Error: This pattern matches values of type "a"
       but a pattern was expected which matches values of type
         "('a : '_representable_layout_1 addressable)"
       The layout of a is any addressable
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be addressable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
|}]

(**** Type parameters at addressable kinds ****)

type ('a : bits8 addressable) req8
[%%expect.type {|
type ('a : bits8 addressable) req8
|}]

type ok = t8 req8
[%%expect.type {|
type ok = t8 req8
|}]

type bad = int req8
[%%expect.error {|
Line 1, characters 11-14:
1 | type bad = int req8
               ^^^
Error: This type "int" should be an instance of type "('a : bits8 addressable)"
       The layout of int is value non_pointer
         because it is the primitive type int.
       But the layout of int must be a sublayout of bits8 addressable
         because of the definition of req8 at line 1, characters 0-34.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

type bad = tb8 req8
[%%expect.error {|
Line 1, characters 11-14:
1 | type bad = tb8 req8
               ^^^
Error: This type "tb8" should be an instance of type "('a : bits8 addressable)"
       The layout of tb8 is bits8
         because of the definition of tb8 at line 1, characters 0-16.
       But the layout of tb8 must be a sublayout of bits8 addressable
         because of the definition of req8 at line 1, characters 0-34.
|}]
[%%expect.type {|
|}]

(**** Interaction with scannable axes ****)

type t : value non_pointer addressable
[%%expect.warn {|
Line 1, characters 27-38:
1 | type t : value non_pointer addressable
                               ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value non_pointer".
|}]
[%%expect.type {|
type t : value non_pointer
|}]

type t : any addressable non_null
[%%expect.type {|
type t : any non_null addressable
|}]

(* In an intersection, one side can contribute a scannable axis and the other
   addressability *)
type ('a : any non_null) refined = 'a req
[%%expect.warn {|
Line 1, characters 6-23:
1 | type ('a : any non_null) refined = 'a req
          ^^^^^^^^^^^^^^^^^
Warning 181 [imprecise-kind-annotation]: The type variable `'a'
  was annotated with kind `any non_null'
  but was inferred to have kind `any non_null addressable'.
|}]
[%%expect.type {|
type ('a : any non_null addressable) refined = 'a req
|}]

(* The scannable-axis operator is ignored on a non-scannable kind, but
   [addressable] is not ignored *)
type t : bits8 addressable non_null
[%%expect.warn {|
Line 1, characters 27-35:
1 | type t : bits8 addressable non_null
                               ^^^^^^^^
Warning 184 [ignored-kind-modifier]: The kind modifier "non_null" has no effect on the kind "bits8".
|}]
[%%expect.type {|
type t : bits8 addressable
|}]

type t : bits8 non_null addressable
[%%expect.warn {|
Line 1, characters 15-23:
1 | type t : bits8 non_null addressable
                   ^^^^^^^^
Warning 184 [ignored-kind-modifier]: The kind modifier "non_null" has no effect on the kind "bits8".
|}]
[%%expect.type {|
type t : bits8 addressable
|}]

type t : value addressable mod portable [@@warning "-183"]
[%%expect.type {|
type t : value mod portable
|}]

(**** [@unpacked] looks through [addressable] on products ****)

(* Addressability does not change the out-of-block product representation,
   so a made-addressable product can be unpacked into C stub arguments. *)
type tup : (bits32 & bits32) addressable
[%%expect.type {|
type tup : (bits32 & bits32) addressable
|}]

external ext_unpack_addressable : (tup [@unpacked]) -> int = "foo" "bar"
[%%expect.type {|
external ext_unpack_addressable : (tup [@unpacked]) -> int = "foo" "bar"
|}]

(* ... but a made-addressable non-product still cannot be unpacked *)
external bad : (t8 [@unpacked]) -> int = "foo" "bar"
[%%expect.error {|
Line 1, characters 16-18:
1 | external bad : (t8 [@unpacked]) -> int = "foo" "bar"
                    ^^
Error: Don't know how to unpack this type.
       Only types with product layouts can be marked "unpacked".
|}]
[%%expect.type {|
|}]

(**** Abstract kinds ****)

(* [addressable] on an abstract kind is recorded and applied when the kind is
   expanded; see [abstract_kinds.ml] for more tests. *)
kind_ k

type t : k addressable
[%%expect.type {|
kind_ k
type t : k addressable
|}]

kind_ ka = value addressable
[%%expect.warn {|
Line 1, characters 17-28:
1 | kind_ ka = value addressable
                     ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value".
|}]
[%%expect.type {|
kind_ ka = value
|}]

type t : ka
[%%expect.type {|
type t
|}]

(**** Printing of partially-solved sorts ****)

(* A wrapper made redundant by unification (here, the second component's
   variable is filled with [value]) is not printed back. *)
let bad (x : ('a : (value & float64) addressable)) (y : #('b * 'c)) =
  if true then x else y
[%%expect.error {|
Line 2, characters 22-23:
2 |   if true then x else y
                          ^
Error: The value "y" has type "#('b * 'c)" but an expression was expected of type
         "('a : (value & float64) addressable)"
       The layout of #('b * 'c) is
           value_or_null & '_representable_layout_2 addressable
         because it is an unboxed tuple.
       But the layout of #('b * 'c) must be a sublayout of
           (value & float64) addressable
         because of the annotation on the type variable 'a.
|}]
[%%expect.type {|
|}]
