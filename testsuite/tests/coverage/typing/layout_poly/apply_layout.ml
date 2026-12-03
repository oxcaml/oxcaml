(* TEST
   flags = "-extension layout_poly_alpha";
   oxpect;
*)

(* From testsuite/tests/layout_poly/apply_layout.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S = sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b -> unit
end
[%%expect.type {|
module type S = sig val poly_ f : 'a -> 'b -> unit end
|}]

module F (M : S @ static) : sig
  val g : int
end = struct
  let poly_ g = M.f
end
[%%expect.error {|
File "_", line 3, characters 16-19:
Error: This expression is not allowed in a let poly_ definition;
       it must be a function.
|}]

(* Binding_op from a module signature raises the unsupported error *)
module F (M : sig
  val ( let+ ) : layout_ x. ('a : x). 'a -> ('a -> 'b) -> 'b
end @ static) = struct
  open M
  let g = let+ x = 42 in x
end
[%%expect.error {|
File "_", line 4, characters 10-14:
Error: Instantiation of layout-polymorphic values is not yet supported for binding operators.
|}]
