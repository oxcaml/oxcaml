(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-err-msg/annots.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(*********************)
(* Annotation errors *)
type ('a : value) value = unit
[%%expect.type {|
type 'a value = unit
|}]

(* Type_declaration *)
type t_void : void
and t = t_void value
[%%expect.error {|
File "_", line 1, characters 8-14:
Error: This type t_void = ('a : any) should be an instance of type
         ('b : value)
       The layout of t_void is void
         because of the annotation on the declaration of the type t_void.
       But the layout of t_void must be a value layout
         because of the definition of value at file "<phrase_0>", line 1, characters 0-30.
|}]

(* Constructor_type_parameter *)
type _ g = A : ('a: void) . 'a value -> unit g
[%%expect.error {|
File "_", line 1, characters 28-30:
Error: This type ('a : void) should be an instance of type ('b : value)
       The layout of 'a is void
         because of the annotation on a in the declaration of constructor A.
       But the layout of 'a must be a value layout
         because of the definition of value at file "<phrase_0>", line 1, characters 0-30.
|}]

(* Type_wildcard *)
type t = 'a -> int as (_ : void)
[%%expect.error {|
File "_", line 1, characters 27-31:
Error: Bad layout annotation:
         The layout of 'a -> int is value non_float
           because it's a function type.
         But the layout of 'a -> int must be a sublayout of void
           because of the annotation on the wildcard _ at file "<phrase_3>", line 1, characters 27-31.
         Note: The kinds mutable_data, immutable_data, and sync_data have
         the layout value non_float.
|}]
