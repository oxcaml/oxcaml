(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(* From testsuite/tests/layout_poly/val_poly.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S = sig
  val foo : layout_ x. ('a : value) ('b : value). 'a -> 'b
end
[%%expect.type {|
module type S = sig val foo : layout_ l. 'a -> 'b end
|}]

module type S = sig
  val bar : layout_ x x. ('a : x) ('b : x). 'a -> 'b
  val baz : layout_ x x x. ('a : x) ('b : x). 'a -> 'b
end
[%%expect.type {|
module type S =
  sig
    val bar : layout_ l l0. ('a : l0) ('b : l0). 'a -> 'b
    val baz : layout_ l l0 l1. ('a : l1) ('b : l1). 'a -> 'b
  end
|}]

(* the layout variables are rigid and cannot be constrained *)
module type T = sig
  type ('a : value) t
  val bar : layout_ x y. ('a : x) ('b : y). 'a t * 'b t -> unit
end
[%%expect.error {|
File "_", line 2, characters 44-46:
Error: This type ('a : x) should be an instance of type ('b : value)
       The layout of 'a is the abstract kind x
         because of the annotation on the universal variable 'a.
       But the layout of 'a must overlap with value
         because of the definition of t at file "<phrase_2>", line 1, characters 2-21.
|}]

(* implementation has more variables than the interface *)
module F2 (M : sig
  val f : layout_ x y. ('a : x). 'a -> 'a
end @ static) : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end = M
[%%expect.type {|
module F2 :
  functor (M : sig val f : layout_ l l0. ('a : l). 'a -> 'a end @ static) ->
    sig val poly_ f : 'a -> 'a end
|}]

module F_value_inst (M : sig
  val f : layout_ x. ('a : x separable non_null). 'a -> 'a
end @ static) : sig
  val f : 'a -> 'a
end = M
[%%expect.type {|
module F_value_inst :
  functor (M : sig val poly_ f : 'a -> 'a end @ static) ->
    sig val f : 'a -> 'a end
|}]

module F (M : sig
  val f : layout_ x. ('a : x) ('b : x). 'a -> 'b
end @ static) : sig
  val f : layout_ x. 'a -> 'b
end = M
[%%expect.error {|
File "_", line 4, characters 6-7:
Error: Coercing this module constructs a new layout-polymorphic value,
       which is not supported yet.
|}]
[%%expect.type {|
module F :
  functor
    (M : sig val f : layout_ l. ('a : l) ('b : l). 'a -> 'b end @ static) ->
    sig val f : layout_ l. 'a -> 'b end
|}]

(* layout_ in a general type annotation is not yet supported *)
let _ = (fun (x : layout_ a. ('t : a). 't) -> x)
[%%expect.error {|
File "_", line 1, characters 18-41:
Error: Layout polymorphism is not supported in term-level type annotations
|}]

module F (M : sig val f : layout_ x. ('a : x). 'a -> 'a end  @ static) = struct
  let () = let _ = M.f in ()
end
[%%expect.type {|
module F : functor (M : sig val poly_ f : 'a -> 'a end @ static) -> sig end
|}]

(* CR zqian: the error message prints <genvar> because jkind error elaboration
happens outside of the jkind checking (where the genvar has a proper name like
[l]. *)
module F (M : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x). 'a -> 'b
end) : sig
  val bar : layout_ x. ('a : x) ('b : x). 'a -> 'b
end = M
[%%expect.error {|
File "_", line 4, characters 6-7:
Error: Signature mismatch:
       Modules do not match:
         sig
           val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b
         end
       is not included in
         sig val bar : layout_ l. ('a : l) ('b : l). 'a -> 'b end
       Values do not match:
         val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b
       is not included in
         val bar : layout_ l. ('a : l) ('b : l). 'a -> 'b
       The type 'a -> 'b is not compatible with the type 'c -> 'd
       The kind of 'a is <genvar>
         because of the definition of bar at file "<phrase_8>", line 3, characters 2-50.
       But the kind of 'a must be a subkind of <genvar> mod contended
         because of the definition of bar at file "<phrase_8>", line 1, characters 2-64.
       File "<phrase_8>", line 3, characters 2-50: Expected declaration
       File "<phrase_8>", line 1, characters 2-64: Actual declaration
|}]

(* When quantified and unconstrained, type variables still have kind value *)
module type S = sig
  val poly_ foo2 : 'a 'b. 'a -> 'b -> #('a * 'b)
end
[%%expect.warn {|
File "_", line 1, characters 19-48:
Warning 219: This value description has no layout-polymorphic type variables,
  so "poly_" has no effect. Consider using a regular "val" instead.
|}]
[%%expect.type {|
module type S = sig val foo2 : 'a -> 'b -> #('a * 'b) end
|}]

(* Type scheme with a subset of polymorphic type variables that are explicitly
   forall-bound *)
module type S = sig
  val poly_ foo3 : 'a. 'a -> 'b -> #('a * 'b)
end
[%%expect.type {|
module type S = sig val poly_ foo3 : 'a. 'a -> 'b -> #('a * 'b) end
|}]

(* Interaction between "val poly_" and "layout_". Currently errors.
   CR-soon aivaskovic: allow combining them after deciding what order layout
   variables should have inside "layout_". *)
module type S = sig
  val poly_ bar : layout_ x. ('b : x). 'a -> 'b -> #('a * 'b)
end
[%%expect.error {|
File "_", line 1, characters 18-61:
Error: The layout_ keyword is not supported inside layout-polymorphic
       value descriptions introduced using val poly_.
|}]

(* CR-soon layouts aivaskovic: uncomment this test once layout variables can
   appear in products *)
(* module type S = sig
 *   val lpoly_prod : layout_ l. ('a : value & l) 'b. 'a -> 'b -> #('a * 'b)
 * end
 *  *)
(** Nested generalize **)

(* both [val poly_] and the inclusion check for unifying packages generalizes *)
module type A = sig val x : int end
[%%expect.type {|
module type A = sig val x : int end
|}]
module type B = sig val x : int end
[%%expect.type {|
module type B = sig val x : int end
|}]
module type T = sig
  val poly_ f : ((module A) as 'a) -> ((module B) as 'a) -> 'b
end
[%%expect.type {|
module type T = sig val poly_ f : (module B) -> (module B) -> 'b end
|}]

(** Classes and objects **)

module type Class = module type of struct
  class c = let poly_ id x = x in object end
end
[%%expect.error {|
File "_", line 1, characters 12-30:
Error: Defining layout-polymorphic values is not yet supported in classes.
|}]
