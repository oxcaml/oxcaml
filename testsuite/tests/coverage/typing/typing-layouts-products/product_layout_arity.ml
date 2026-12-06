(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-products/product_layout_arity.ml, an expect test. *)

(* A product layout is only related to products of the same arity, and not
   to a box, which is a value. *)

type ('a : value & value) pair
[%%expect.type {|
type ('a : value & value) pair
|}]
type ('a : value & value & value) triple
[%%expect.type {|
type ('a : value & value & value) triple
|}]
type ('a : any) both = 'a pair * 'a triple
[%%expect.error {|
File "_", line 1, characters 33-35:
Error: This type ('a : value & value) should be an instance of type
         ('b : value & value & value)
       The layout of 'a is value & value
         because of the definition of pair at file "<phrase_0>", line 1, characters 0-30.
       But the layout of 'a must overlap with value & value & value
         because of the definition of triple at file "<phrase_1>", line 1, characters 0-40.
|}]


type t : value & value
[%%expect.type {|
type t : value & value
|}]
type s : value & value & value = t
[%%expect.error {|
File "_", line 1, characters 0-34:
Error: The layout of type t is value & value
         because of the definition of t at file "<phrase_3>", line 1, characters 0-22.
       But the layout of type t must be a sublayout of value & value & value
         because of the definition of s at file "<phrase_4>", line 1, characters 0-34.
|}]


type ('a : bits8 box) boxed
[%%expect.type {|
type ('a : bits8 box) boxed
|}]
type ('a : any) both = 'a boxed * 'a pair
[%%expect.error {|
File "_", line 1, characters 34-36:
Error: This type ('a : bits8 box) should be an instance of type
         ('b : value & value)
       The layout of 'a is value non_pointer
         because of the definition of boxed at file "<phrase_5>", line 1, characters 0-27.
       But the layout of 'a must overlap with value & value
         because of the definition of pair at file "<phrase_0>", line 1, characters 0-30.
       Note: The layout of immediate is value non_pointer.
|}]


type t : bits8 box
[%%expect.type {|
type t : bits8 box
|}]
type s : value & value = t
[%%expect.error {|
File "_", line 1, characters 0-26:
Error: The layout of type t is value non_pointer
         because of the definition of t at file "<phrase_7>", line 1, characters 0-18.
       But the layout of type t must be a sublayout of value & value
         because of the definition of s at file "<phrase_8>", line 1, characters 0-26.
       Note: The layout of immediate is value non_pointer.
|}]

