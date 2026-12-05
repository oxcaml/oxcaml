(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-layouts-addressable/basics.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

(**** Basic addressable kinds and printing ****)

type t8 : bits8 addressable
[%%expect.type {|
type t8 : bits8 addressable
|}]

(**** [l addressable] is below [l] when each component of [l] is [any] or
      addressable ****)

(* [bits8 addressable] is addressable, and [any addressable] is below
   [any]. *)
module M : sig
  type t : bits8 addressable & any
end = struct
  type t : (bits8 addressable & any) addressable
end
[%%expect.type {|
module M : sig type t : bits8 addressable & any end
|}]

module M : sig
  type t : (bits8 & bits8) addressable
end = struct
  type t : bits8 addressable & bits8 addressable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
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
         because of the definition of t at file "<phrase_2>", line 3, characters 2-48.
       But the layout of the first must be a sublayout of 
           (bits8 & bits8) addressable
         because of the definition of t at file "<phrase_2>", line 1, characters 2-38.
       File "<phrase_2>", line 1, characters 2-38: Expected declaration
       File "<phrase_2>", line 3, characters 2-48: Actual declaration
|}]

type r : bits8 addressable & bits64 = #{ a : t8; b : int64_u }
[%%expect.type {|
type r = #{ a : t8; b : int64_u; }
|}]

let proj (#{ a; b = _ } : r) = a
[%%expect.type {|
val proj : r -> t8
|}]

external bad : (t8 [@unpacked]) -> int = "foo" "bar"
[%%expect.error {|
File "_", line 1, characters 16-18:
Error: Don't know how to unpack this type.
       Only types with product layouts can be marked unpacked.
|}]

(**** Printing of partially-solved sorts ****)

(* A wrapper made redundant by unification (here, the second component's
   variable is filled with [value]) is not printed back. *)
let bad (x : ('a : (float64 & value) addressable)) (y : #('b * 'c)) =
  if true then x else y
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The value y has type #('b * 'c) but an expression was expected of type
         ('a : (float64 & value) addressable)
       The layout of #('b * 'c) is 
           '_representable_layout_1 addressable
           & '_representable_layout_2 addressable
         because it is an unboxed tuple.
       But the layout of #('b * 'c) must be a sublayout of 
           (float64 & value) addressable
         because of the annotation on the type variable 'a.
|}]
