(* TEST
   flags = "-extension layout_poly_alpha";
   oxpect;
*)

(* From testsuite/tests/layout_poly/poly_and_repr.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a r = {a : 'a}
[%%expect.type {|
type 'a r = { a : 'a; }
|}]

(* test [flatten_sort] on [Sort.univar] *)
let x : (repr_ 'a). 'a r = {a = "hello"}
[%%expect.error {|
File "_", line 1, characters 20-22:
Error: This type ('a : a) should be an instance of type ('b : value)
       The layout of 'a is a
         because it's the layout polymorphic type.
       But the layout of 'a must be a value layout
         because of the definition of r at file "<phrase_0>", line 1, characters 0-20.
|}]


type r = {a : int}
[%%expect.type {|
type r = { a : int; }
|}]

(* test [extract_concrete_typedecl] on [Trepr] *)
let f (r : (repr_ 'a). r) = r.a
[%%expect.error {|
File "_", line 1, characters 28-29:
Error: This expression has type r which is not a record type.
|}]


type t = Foo of { a : (repr_ 'a). 'a }
[%%expect.error {|
File "_", line 1, characters 22-36:
Error: Layout polymorphism is unsupported in this context.
|}]


