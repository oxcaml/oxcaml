(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-err-msg/immediate.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Immediate_polymorphic_variant *)
type ('a: void) t = 'a
[%%expect.type {|
type ('a : void) t = 'a
|}]
let f (x: [`A | `B]): 'a t = x
[%%expect.error {|
File "_", line 1, characters 29-30:
Error: The value x has type [ `A | `B ]
       but an expression was expected of type 'a t = ('a : void)
       The layout of [ `A | `B ] is value non_pointer
         because it's an enumeration variant type (all constructors are constant).
       But the layout of [ `A | `B ] must be a sublayout of void
         because of the definition of t at file "<phrase_0>", line 1, characters 0-22.
       Note: The layout of immediate is value non_pointer.
|}]
