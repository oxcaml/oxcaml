(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-addressable/layout_poly.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* [@layout_poly] accepts variables bounded at [any addressable]: each use
   site gets the shared fresh sort, additionally constrained to be
   addressable. *)
external id_addressable : ('a : any addressable). 'a -> 'a = "%identity"
  [@@layout_poly]
[%%expect.type {|
external id_addressable : ('a : any addressable). 'a -> 'a = "%identity"
  [@@layout_poly]
|}]

type b8a : bits8 addressable
[%%expect.type {|
type b8a : bits8 addressable
|}]

type b8 : bits8
[%%expect.type {|
type b8 : bits8
|}]

(* Rejected at unaddressable kinds *)
let bad (x : b8) = id_addressable x
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: The value x has type b8 but an expression was expected of type
         ('a : '_representable_layout_1 addressable)
       The layout of b8 is bits8
         because of the definition of b8 at file "<phrase_2>", line 1, characters 0-15.
       But the layout of b8 must be addressable
         because we must know concretely how to return a function result.
|}]

(* Variables at [any] and [any addressable] share the same sort, but only
   the latter is constrained to be addressable *)
external magic_to_addressable :
  ('a : any) ('b : any addressable). 'a -> 'b = "%identity"
  [@@layout_poly]
[%%expect.type {|
external magic_to_addressable : ('a : any) ('b : any addressable). 'a -> 'b
  = "%identity" [@@layout_poly]
|}]

(* ...but [b8]'s kind [bits8] does not *)
let bad (x : b8) : b8 = magic_to_addressable x
[%%expect.error {|
File "_", line 1, characters 24-46:
Error: This expression has type ('a : bits8 addressable)
       but an expression was expected of type b8
       The layout of b8 is bits8
         because of the definition of b8 at file "<phrase_2>", line 1, characters 0-15.
       But the layout of b8 must be a sublayout of bits8 addressable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]

(* [any & any] also meets [any addressable], even though [any] itself is not
   addressable. *)
let f_any (x : ('a : any & any)) = id_addressable x
[%%expect.type {|
val f_any : ('a : value_or_null & value_or_null). 'a -> 'a
|}]

let g_any (y : r) = f_any y
[%%expect.error {|
File "_", line 1, characters 15-16:
Error: Unbound type constructor r
|}]

(* Constraining types with product kinds to be addressable (in a way that
   exercises [Jkind.decompose_product] because the kind stored on the
   declaration of [mixed_pair] is approximate). *)
type ('a : any) mixed_pair = #{ a : 'a; b : string }
[%%expect.type {|
type ('a : any) mixed_pair = #{ a : 'a; b : string; }
|}]

let ok (y : b8a mixed_pair) = id_addressable y
[%%expect.type {|
val ok : b8a mixed_pair -> b8a mixed_pair
|}]
