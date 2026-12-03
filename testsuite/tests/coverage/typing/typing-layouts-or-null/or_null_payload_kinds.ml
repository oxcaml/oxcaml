(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-or-null/or_null_payload_kinds.ml, an expect test. *)

(* The payload of an [@@or_null] type must be a non-null value. *)

(* A box is a non-null value. *)
type ('a : bits8 box) t = Nope | Yep of 'a [@@or_null]
[%%expect.type {|
type ('a : bits8 box) t = Nope | Yep of 'a [@@or_null]
|}]


(* An abstract kind might not be. *)
kind_ k
type ('a : k) t = Nope | Yep of 'a [@@or_null]
[%%expect.error {|
File "_", line 1, characters 32-34:
Error: The layout of type 'a is the abstract kind k
         because of the annotation on 'a in the declaration of the type t.
       But the layout of type 'a must overlap with value_maybe_separable
         because the payload of t has layout value.
|}]
(* CR-someday lwhite: the requirement is printed as [value_maybe_separable]
   but described as "layout value". *)


(* [any non_null addressable] is narrowed down to a non-null value. *)
type ('a : any non_null addressable) t = Nope | Yep of 'a [@@or_null]
[%%expect.type {|
type ('a : value_maybe_separable) t = Nope | Yep of 'a [@@or_null]
|}]


(* But [int or_null] is not [non_null]. *)
type ('a : any non_null addressable) s
[%%expect.type {|
type ('a : any non_null addressable) s
|}]
type u = int or_null s
[%%expect.error {|
File "_", line 1, characters 9-20:
Error: This type int or_null should be an instance of type
         ('a : any non_null addressable)
       The layout of int or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of int or_null must be a sublayout of 
           any non_null addressable
         because of the definition of s at file "<phrase_4>", line 1, characters 0-38.
|}]

