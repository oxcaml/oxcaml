(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-void/basics_void.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type unit_u : void mod everything
[%%expect.type {|
type unit_u : void mod everything
|}]

(* With-bounds for all-void variants *)
type key : void
[%%expect.type {|
type key : void
|}]
type key_holder1 : immediate with key = A of key [@immediate_all_void_constructor]
[%%expect.type {|
type key_holder1 = A of key [@immediate_all_void_constructor]
|}]
type ('a : void) r = #{ a : 'a }
[%%expect.type {|
type ('a : void) r = #{ a : 'a; }
|}]
type key_holder2 : immediate with key =
  | A of #(unit_u * key r) [@immediate_all_void_constructor]
[%%expect.type {|
type key_holder2 = A of #(unit_u * key r) [@immediate_all_void_constructor]
|}]

type bad : immediate = A of #(unit_u * key r) [@immediate_all_void_constructor]
[%%expect.error {|
File "_", line 1, characters 0-79:
Error: This type definition does not satisfy its kind annotation immediate,
       because key is not mod global many stateless immutable.
|}]

(* All-`void` boxed and inline records *)
type u1 = #{ a : unit_u }
[%%expect.type {|
type u1 = #{ a : unit_u; }
|}]
type u2 = #{ a : unit_u; b : unit_u }
[%%expect.type {|
type u2 = #{ a : unit_u; b : unit_u; }
|}]
type u3 = { a : unit_u } [@@unboxed]
[%%expect.type {|
type u3 = { a : unit_u; } [@@unboxed]
|}]
type nested = #{ a : unit_u; b : #(unit_u * unit_u) }
[%%expect.type {|
type nested = #{ a : unit_u; b : #(unit_u * unit_u); }
|}]
type b1 = { a : unit_u }
[%%expect.type {|
type b1 = { a : unit_u; }
|}]
type b1_unboxed : void = b1#
[%%expect.type {|
type b1_unboxed = b1#
|}]
type inline = A of { a : nested }
[%%expect.type {|
type inline = A of { a : nested; }
|}]

(* [void] in arrays is not yet allowed *)
external length : ('a : any mod separable) . 'a array -> int = "%array_length"
[@@layout_poly]
[%%expect.type {|
external length : ('a : any separable). 'a array -> int = "%array_length"
  [@@layout_poly]
|}]
external get : ('a : any mod separable). 'a array -> int -> 'a = "%array_safe_get"
[@@layout_poly]
[%%expect.type {|
external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
|}]

let f (a : u3 array) i = get a i
[%%expect.error {|
File "_", line 1, characters 29-30:
Error: Types whose layout contains [void] are not yet supported in arrays.
|}]
[%%expect.type {|
val f : u3 array -> int -> u3
|}]
