(* TEST
 flags = "-extension layouts_alpha -extension layout_poly_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-addressable/layout_vars.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* fails *)
(* CR-someday jbachurski: The error message mentions <genvar> because the ['a]
   comes from a type scheme with a [poly_], which does not introduce named
   sort variables using [print_with_genvars].
   That logic should be fixed anyhow so names appear like written by the user. *)
module type Inclusion_widening = module type of struct
  module F (M : sig
    val g : layout_ x. ('a : x addressable). 'a -> 'a
  end @ static) : sig
    val g : layout_ x. ('a : x). 'a -> 'a
  end = M
end
[%%expect.error {|
File "_", line 5, characters 8-9:
Error: Signature mismatch:
       Modules do not match:
         sig val g : layout_ l. ('a : l addressable). 'a -> 'a end
       is not included in
         sig val poly_ g : 'a -> 'a end
       Values do not match:
         val g : layout_ l. ('a : l addressable). 'a -> 'a
       is not included in
         val poly_ g : 'a -> 'a
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The kind of 'a is <genvar> addressable
         because of the definition of g at file "<phrase_0>", line 4, characters 4-41.
       But the kind of 'a must be a subkind of <genvar> addressable
         because of the definition of g at file "<phrase_0>", line 2, characters 4-53.
       File "<phrase_0>", line 4, characters 4-41: Expected declaration
       File "<phrase_0>", line 2, characters 4-53: Actual declaration
|}]

(* fine -- correct in this order, since we set [x = bits8 addressable] first *)
module type Inclusion_incomplete_but_swapped_ok = module type of struct
  module F (M : sig
    val g : layout_ x. ('a : x) ('b : x addressable). 'a -> 'b
  end @ static) : sig
    val g : ('a : bits8 addressable) ('b : bits8 addressable). 'a -> 'b
  end = M
end
[%%expect.type {|
module type Inclusion_incomplete_but_swapped_ok =
  sig
    module F :
      functor
        (M : sig
               val g : layout_ l. ('a : l) ('b : l addressable). 'a -> 'b
             end @ static)
        ->
        sig
          val g : ('a : bits8 addressable) ('b : bits8 addressable). 'a -> 'b
        end
      @@ stateless
  end
|}]
