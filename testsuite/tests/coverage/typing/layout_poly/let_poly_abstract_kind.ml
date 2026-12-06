(* TEST
 flags = "-extension layout_poly_alpha -extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/let_poly_abstract_kind.ml, an expect test. *)

(* A layout-polymorphic function can also be polymorphic over a type variable
   of an abstract kind, which has no layout. *)
kind_ k
type ('b : k) t
[%%expect.type {|
type ('b : k) t
|}]
let poly_ f (x : 'b t) y = y
[%%expect.type {|
val poly_ f : ('b : k). 'b t -> 'a -> 'a
|}]

