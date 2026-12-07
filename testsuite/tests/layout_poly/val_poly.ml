(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Sort-polymorphic value declarations in module types *)
module type S = sig
  val foo : layout_ x y. ('a : x) ('b : y). 'a -> 'b
  val bar : layout_ x y. ('a : x) ('b : y). ('a * 'b) -> unit
end
[%%expect.type {|
module type S =
  sig val poly_ foo : 'a -> 'b val poly_ bar : 'a * 'b -> unit end
|}]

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
Line 3, characters 44-46:
3 |   val bar : layout_ x y. ('a : x) ('b : y). 'a t * 'b t -> unit
                                                ^^
Error: This type "('a : x)" should be an instance of type "('b : value)"
       The layout of 'a is the abstract kind x
         because of the annotation on the universal variable 'a.
       But the layout of 'a must overlap with value
         because of the definition of t at line 2, characters 2-21.
|}]
[%%expect.type {|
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

(* implementation has fewer variables than the interface *)
module F2 (M : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end @ static) : sig
  val f : layout_ x y. ('a : x). 'a -> 'a
end = M
[%%expect.type {|
module F2 :
  functor (M : sig val poly_ f : 'a -> 'a end @ static) ->
    sig val f : layout_ l l0. ('a : l). 'a -> 'a end
|}]

(* same arity, but used different variable *)
module F2 (M : sig
  val f : layout_ x y. ('a : x). 'a -> 'a
end @ static) : sig
  val f : layout_ x y. ('b : y). 'b -> 'b
end = M
[%%expect.type {|
module F2 :
  functor (M : sig val f : layout_ l l0. ('a : l). 'a -> 'a end @ static) ->
    sig val f : layout_ l l0. ('b : l0). 'b -> 'b end
|}]

module F2 (M : sig
  val f : layout_ x y. ('a : x). 'a -> 'a
end @ static) : sig
  val f : layout_ y x. ('b : x). 'b -> 'b
end = M
[%%expect.type {|
module F2 :
  functor (M : sig val f : layout_ l l0. ('a : l). 'a -> 'a end @ static) ->
    sig val f : layout_ l l0. ('b : l0). 'b -> 'b end
|}]

(* some alpha renaming *)
module F1 (M : sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b
end) : sig
  val f : layout_ p q. ('a : p) ('b : q). 'a -> 'b
end = M
[%%expect.type {|
module F1 :
  functor (M : sig val poly_ f : 'a -> 'b end) ->
    sig val poly_ f : 'a -> 'b end
|}]

(* layout-poly is not included in non-poly functions, even tho the former can be instantiate to the latter. *)
module F_value_or_null_inst (M : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end @ static) : sig
  val f : 'a -> 'a
end = M
[%%expect.type {|
module F_value_or_null_inst :
  functor (M : sig val poly_ f : 'a -> 'a end @ static) ->
    sig val f : 'a -> 'a end
|}]

module F_value_or_null_gen (M : sig
  val f : 'a -> 'a
end @ static) : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a end
       is not included in
         sig val poly_ f : 'a -> 'a end
       Values do not match:
         val f : 'a -> 'a
       is not included in
         val poly_ f : 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The layout of 'a is value_or_null
         because of the definition of f at line 4, characters 2-39.
       But the layout of 'a must be a sublayout of value
         because of the definition of f at line 2, characters 2-18.
|}]
[%%expect.type {|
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

module F_value_gen (M : sig
  val f : 'a -> 'a
end @ static) : sig
  val f : layout_ x. ('a : x separable non_null). 'a -> 'a
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a end
       is not included in
         sig val poly_ f : 'a -> 'a end
       Values do not match:
         val f : 'a -> 'a
       is not included in
         val poly_ f : 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The kind of 'a is value
         because of the definition of f at line 4, characters 2-58.
       But the kind of 'a must be a subkind of value
         because of the definition of f at line 2, characters 2-18.
|}]
[%%expect.type {|
|}]

module F_bits64_inst (M : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end @ static) : sig
  val f : ('a : bits64). 'a -> 'a
end = M
[%%expect.type {|
module F_bits64_inst :
  functor (M : sig val poly_ f : 'a -> 'a end @ static) ->
    sig val f : ('a : bits64). 'a -> 'a end
|}]

module F_bits64_gen (M : sig
  val f : ('a : bits64). 'a -> 'a
end @ static) : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : bits64). 'a -> 'a end
       is not included in
         sig val poly_ f : 'a -> 'a end
       Values do not match:
         val f : ('a : bits64). 'a -> 'a
       is not included in
         val poly_ f : 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The kind of 'a is bits64
         because of the definition of f at line 4, characters 2-39.
       But the kind of 'a must be a subkind of bits64
         because of the definition of f at line 2, characters 2-33.
|}]
[%%expect.type {|
|}]

(* sort variables cannot instantiate to [any] *)
module F_any_inst (M : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end @ static) : sig
  val f : ('a : any). 'a -> 'a
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig val poly_ f : 'a -> 'a end
       is not included in
         sig val f : ('a : any). 'a -> 'a end
       Values do not match:
         val poly_ f : 'a -> 'a
       is not included in
         val f : ('a : any). 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The layout of 'a is any
         because of the definition of f at line 4, characters 2-30.
       But the layout of 'a must be a value layout
         because of the definition of f at line 2, characters 2-39.
|}]
[%%expect.type {|
|}]

(* [any]-bounded variables can be used to generalize over all layouts *)
module F_any_gen (M : sig
  val f : ('a : any). 'a -> 'a
end @ static) : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end = M
[%%expect.type {|
module F_any_gen :
  functor (M : sig val f : ('a : any). 'a -> 'a end @ static) ->
    sig val poly_ f : 'a -> 'a end
|}]

(* Ordering: both use first var on both sides - same position, should succeed *)
module FO1 (M : sig
  val f : layout_ x y. ('a : x) ('b : x). 'a -> 'b
end) : sig
  val f : layout_ p q. ('a : p) ('b : p). 'a -> 'b
end = M
[%%expect.type {|
module FO1 :
  functor (M : sig val f : layout_ l l0. ('a : l) ('b : l). 'a -> 'b end) ->
    sig val f : layout_ l l0. ('a : l) ('b : l). 'a -> 'b end
|}]

module F (M : sig
  val f : layout_ x. ('a : x) ('b : x). 'a -> 'b
end @ static) : sig
  val f : layout_ x. 'a -> 'b
end = M
[%%expect.type {|
module F :
  functor
    (M : sig val f : layout_ l. ('a : l) ('b : l). 'a -> 'b end @ static) ->
    sig val f : layout_ l. 'a -> 'b end
|}]

(* Ordering: sort var in the same order, type var in different order, accepted. *)
module FO3(M : sig
  val f : layout_ p q. ('a : p) ('b : q). 'a -> 'b
end) : sig
  val f : layout_ p' q'. ('b : q') ('a : p'). 'a -> 'b
end = M
[%%expect.type {|
module FO3 :
  functor (M : sig val poly_ f : 'a -> 'b end) ->
    sig val poly_ f : 'a -> 'b end
|}]

(* Ordering: sorts swapped between sides, accepted *)
module FO3 (M : sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b
end @ static) :  sig
  val f : layout_ p q. ('a : q) ('b : p). 'a -> 'b
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Coercing this module constructs a new layout-polymorphic value,
       which is not supported yet.
|}]
[%%expect.type {|
module FO3 :
  functor (M : sig val poly_ f : 'a -> 'b end @ static) ->
    sig val f : layout_ l l0. ('a : l0) ('b : l). 'a -> 'b end
|}]

(* layout_ in a general type annotation is not yet supported *)
let _ = (fun (x : layout_ a. ('t : a). 't) -> x)
[%%expect.error {|
Line 1, characters 18-41:
1 | let _ = (fun (x : layout_ a. ('t : a). 't) -> x)
                      ^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is not supported in term-level type annotations
|}]
[%%expect.type {|
|}]

let f : layout_ a. ('t : a). 't -> 't = fun x -> x
[%%expect.error {|
Line 1, characters 8-37:
1 | let f : layout_ a. ('t : a). 't -> 't = fun x -> x
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is not supported in term-level type annotations
|}]
[%%expect.type {|
|}]

(* layout_ in a record field type is not yet supported *)
type t = { id : layout_ k. ('a : k). 'a -> 'a }
[%%expect.error {|
Line 1, characters 16-45:
1 | type t = { id : layout_ k. ('a : k). 'a -> 'a }
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is not supported in term-level type annotations
|}]
[%%expect.type {|
|}]

module F (M : sig val f : layout_ x. ('a : x). 'a -> 'a end  @ static) = struct
  let () = let _ = M.f in ()
end
[%%expect.type {|
module F : functor (M : sig val poly_ f : 'a -> 'a end @ static) -> sig end
|}]

(* You can add additional constraint on the modal bounds, which doesn't affect
   the layouts *)
module type T = sig
  val bar : layout_ x. ('a : x mod contended) ('b : x). 'a -> 'b
end
[%%expect.type {|
module type T =
  sig val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b end
|}]

module F (M : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x). 'a -> 'b
end) : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x mod contended). 'a -> 'b
end = M
[%%expect.type {|
module F :
  functor
    (M : sig
           val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b
         end)
    ->
    sig
      val bar :
        layout_ l. ('a : l mod contended) ('b : l mod contended). 'a -> 'b
    end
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
Line 5, characters 6-7:
5 | end = M
          ^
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
       The type "'a -> 'b" is not compatible with the type "'c -> 'd"
       The kind of 'a is <genvar>
         because of the definition of bar at line 4, characters 2-50.
       But the kind of 'a must be a subkind of <genvar> mod contended
         because of the definition of bar at line 2, characters 2-64.
|}]
[%%expect.type {|
|}]


module F (M : sig
  val bar : layout_ x. ('a : x) ('b : x). 'a -> 'b
end) : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x). 'a -> 'b
end = M
[%%expect.type {|
module F :
  functor (M : sig val bar : layout_ l. ('a : l) ('b : l). 'a -> 'b end) ->
    sig val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b end
|}]

module F (M : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x mod contended). 'a -> 'b
end) : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x). 'a -> 'b
end = M
[%%expect.error {|
Line 5, characters 6-7:
5 | end = M
          ^
Error: Signature mismatch:
       Modules do not match:
         sig
           val bar :
             layout_ l.
               ('a : l mod contended) ('b : l mod contended). 'a -> 'b
         end
       is not included in
         sig
           val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b
         end
       Values do not match:
         val bar :
           layout_ l. ('a : l mod contended) ('b : l mod contended). 'a -> 'b
       is not included in
         val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b
       The type "'a -> 'b" is not compatible with the type "'a -> 'c"
       The kind of 'a is <genvar>
         because of the definition of bar at line 4, characters 2-64.
       But the kind of 'a must be a subkind of <genvar> mod contended
         because of the definition of bar at line 2, characters 2-78.
|}]
[%%expect.type {|
|}]

module F (M : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x). 'a -> 'b
end) : sig
  val bar : layout_ x. ('a : x mod contended) ('b : x mod contended). 'a -> 'b
end = M
[%%expect.type {|
module F :
  functor
    (M : sig
           val bar : layout_ l. ('a : l mod contended) ('b : l). 'a -> 'b
         end)
    ->
    sig
      val bar :
        layout_ l. ('a : l mod contended) ('b : l mod contended). 'a -> 'b
    end
|}]

(* "val poly_" syntax tests *)

(* Layout variables generated corresponding to free type variables *)
module type S = sig
  val poly_ foo1 : 'a -> 'b -> #('a * 'b)
end
[%%expect.type {|
module type S = sig val poly_ foo1 : 'a -> 'b -> #('a * 'b) end
|}]

(* When quantified and unconstrained, type variables still have kind value *)
module type S = sig
  val poly_ foo2 : 'a 'b. 'a -> 'b -> #('a * 'b)
end
[%%expect.warn {|
Line 2, characters 19-48:
2 |   val poly_ foo2 : 'a 'b. 'a -> 'b -> #('a * 'b)
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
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

(* Order of quantified type variables after typing a layout-polymorphic
   [Ptyp_poly(vars, ty)] depends on the order of type variables in [ty]. *)
module type S = sig
  val poly_ foo4 : 'a. 'b -> 'a -> #('a * 'b)
end
[%%expect.type {|
module type S = sig val poly_ foo4 : 'a. 'b -> 'a -> #('a * 'b) end
|}]

(* Interaction between "val poly_" and "layout_". Currently errors.
   CR-soon aivaskovic: allow combining them after deciding what order layout
   variables should have inside "layout_". *)
module type S = sig
  val poly_ bar : layout_ x. ('b : x). 'a -> 'b -> #('a * 'b)
end
[%%expect.error {|
Line 2, characters 18-61:
2 |   val poly_ bar : layout_ x. ('b : x). 'a -> 'b -> #('a * 'b)
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The "layout_" keyword is not supported inside layout-polymorphic
       value descriptions introduced using "val poly_".
|}]
[%%expect.type {|
|}]

(* Interaction with type variables that are explicitly constrained. *)
module type S = sig
  val poly_ baz1 : 'a ('b : immediate). 'a -> #('b * 'c) -> #('a * 'b * 'c)
end
[%%expect.type {|
module type S =
  sig
    val poly_ baz1 : 'a ('b : immediate). 'a -> #('b * 'c) -> #('a * 'b * 'c)
  end
|}]

module type S = sig
  val poly_ baz2 : ('a : immediate) 'b. 'a -> #('b * 'c) -> #('a * 'b * 'c)
end
[%%expect.type {|
module type S =
  sig
    val poly_ baz2 : ('a : immediate) 'b. 'a -> #('b * 'c) -> #('a * 'b * 'c)
  end
|}]

module type S = sig
  val poly_ baz3 : ('a : immediate) 'b. 'b -> #('a * 'c) -> #('b * 'a * 'c)
end
[%%expect.type {|
module type S =
  sig
    val poly_ baz3 : 'b ('a : immediate). 'b -> #('a * 'c) -> #('b * 'a * 'c)
  end
|}]

module type S = sig
  val poly_ baz4 : ('a : immediate) 'b 'c. 'b -> #('a * 'c) -> #('b * 'a * 'c)
end
[%%expect.warn {|
Line 2, characters 19-78:
2 |   val poly_ baz4 : ('a : immediate) 'b 'c. 'b -> #('a * 'c) -> #('b * 'a * 'c)
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 219: This value description has no layout-polymorphic type variables,
  so "poly_" has no effect. Consider using a regular "val" instead.
|}]
[%%expect.type {|
module type S =
  sig
    val baz4 : 'b ('a : immediate) 'c. 'b -> #('a * 'c) -> #('b * 'a * 'c)
  end
|}]

module type S = sig
  val poly_ baz5 : ('a : immediate). 'b -> #('a * 'c) -> #('b * 'a * 'c)
end
[%%expect.type {|
module type S =
  sig
    val poly_ baz5 : ('a : immediate). 'b -> #('a * 'c) -> #('b * 'a * 'c)
  end
|}]

(* "value" is special and usually a default.
   It is still a default when quantified in "val poly_" type schemes. *)
module type S = sig
  val poly_ baz6 : ('a : value) 'b. 'a -> #('a * 'b * 'c) -> #('a * 'b * 'c)
end
[%%expect.type {|
module type S =
  sig val poly_ baz6 : 'a 'b. 'a -> #('a * 'b * 'c) -> #('a * 'b * 'c) end
|}]

(* "value_or_null" stays the same. *)
module type S = sig
  val poly_ baz7 : ('a : value_or_null) 'b. 'a -> #('a * 'b * 'c) -> #('a * 'b * 'c)
end
[%%expect.type {|
module type S =
  sig val poly_ baz7 : 'a 'b. 'a -> #('a * 'b * 'c) -> #('a * 'b * 'c) end
|}]

type ('a : value) value_list = 'a list

(* "'c is a value and not layout-polymorphic" *)
module type S = sig
  val poly_ baz8 : 'a -> 'b -> 'c value_list -> #('a * 'b * 'c)
end
[%%expect.type {|
type 'a value_list = 'a list
module type S =
  sig val poly_ baz8 : 'c. 'a -> 'b -> 'c value_list -> #('a * 'b * 'c) end
|}]

(* The shorthand omits the layout binders, so it is only used when the layout
   variables appear in bound order. Here they don't ([l0] then [l]), so we keep
   the "layout_" form. *)
module type S = sig
  val const : layout_ l l0. ('a : l0) ('b : l). 'a -> 'b -> 'a
end
[%%expect.type {|
module type S =
  sig val const : layout_ l l0. ('a : l0) ('b : l). 'a -> 'b -> 'a end
|}]

(* [l] is the top jkind of two type variables, not exactly one, so keep the
   "layout_" form. *)
module type S = sig
  val shared : layout_ l. ('a : l) ('b : l). 'a -> 'b
end
[%%expect.type {|
module type S = sig val shared : layout_ l. ('a : l) ('b : l). 'a -> 'b end
|}]

(* [l1] is declared but not the jkind of any type variable, so the shorthand
   (which omits the layout binders) can't represent it; keep the "layout_"
   form. *)
module type S = sig
  val unused : layout_ l0 l1. ('a : l0). 'a -> 'a
end
[%%expect.type {|
module type S = sig val unused : layout_ l l0. ('a : l). 'a -> 'a end
|}]

(* A layout variable appearing in a product (rather than as the top-level jkind
   of a type variable) is rejected before printing, so the shorthand fallback
   for that case is not yet reachable. *)
module type S = sig
  val f : layout_ l. ('a : value & l). 'a -> 'a
end
[%%expect.error {|
Line 2, characters 27-36:
2 |   val f : layout_ l. ('a : value & l). 'a -> 'a
                               ^^^^^^^^^
Error: Abstract kinds are not yet supported in products.
|}]
[%%expect.type {|
|}]

(* CR-soon layouts aivaskovic: uncomment this test once layout variables can
   appear in products *)
(* module type S = sig
 *   val lpoly_prod : layout_ l. ('a : value & l) 'b. 'a -> 'b -> #('a * 'b)
 * end
 * [%%expect {|
 * module type S =
 *   sig
 *     val lpoly_prod :
 *       layout_ l. ('a : value & l) 'b. 'a -> 'b -> #('a * 'b)
 *   end
 * |}] *)

(** Nested generalize **)

(* both [val poly_] and the inclusion check for unifying packages generalizes *)
module type A = sig val x : int end
module type B = sig val x : int end
module type T = sig
  val poly_ f : ((module A) as 'a) -> ((module B) as 'a) -> 'b
end
[%%expect.type {|
module type A = sig val x : int end
module type B = sig val x : int end
module type T = sig val poly_ f : (module B) -> (module B) -> 'b end
|}]

(** Classes and objects **)

module type Class = module type of struct
  class c = let poly_ id x = x in object end
end
[%%expect.error {|
Line 4, characters 12-30:
4 |   class c = let poly_ id x = x in object end
                ^^^^^^^^^^^^^^^^^^
Error: Defining layout-polymorphic values is not yet supported in classes.
|}]
[%%expect.type {|
|}]
