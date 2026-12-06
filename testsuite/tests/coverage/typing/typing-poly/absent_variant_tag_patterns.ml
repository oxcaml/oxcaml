(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-poly/absent_variant_tag_patterns.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* A pattern whose tag is made absent from the type of the scrutinee after
   the pattern is typed, here by unification with a private row type (which is
   fixed), is reported. *)
type u = private [< `A ]
let g (_ : u) = 0
let f x = (match x with `A -> 1 | `B -> 2) + g x
[%%expect.error {|
File "_", line 1, characters 34-36:
Error: This pattern matches values of type [? `B ]
       but a pattern was expected which matches values of type u
       The second variant type is private, it may not allow the tag(s) `B
|}]
