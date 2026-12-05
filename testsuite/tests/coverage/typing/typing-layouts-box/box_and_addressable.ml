(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-box/box_and_addressable.ml, an expect test. *)

(* Boxes are addressable, but an addressable layout needn't be a box. *)

type ('a : bits8 addressable) p
[%%expect.type {|
type ('a : bits8 addressable) p
|}]
type ('a : bits8 box) q
[%%expect.type {|
type ('a : bits8 box) q
|}]
type ('a : any) r = 'a p * 'a q
[%%expect.error {|
File "_", line 1, characters 27-29:
Error: This type ('a : bits8 addressable) should be an instance of type
         ('b : bits8 box)
       The layout of 'a is bits8 addressable
         because of the definition of p at file "<phrase_0>", line 1, characters 0-31.
       But the layout of 'a must be a value layout
         because of the definition of q at file "<phrase_1>", line 1, characters 0-23.
|}]


type ('a : any addressable) p
[%%expect.type {|
type ('a : any addressable) p
|}]
type ('a : any) r = 'a p * 'a q
[%%expect.warn {|
File "_", line 1, characters 6-14:
Warning 181 [imprecise-kind-annotation]: The type variable `'a'
  was annotated with kind `any' but was inferred to have kind `bits8 box'.
|}]
[%%expect.type {|
type ('a : bits8 box) r = 'a p * 'a q
|}]

