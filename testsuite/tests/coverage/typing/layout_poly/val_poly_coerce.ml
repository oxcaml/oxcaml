(* TEST
 flags = "-extension layout_poly_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/layout_poly/val_poly_coerce.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(** coercions on the [%opaque] primitive **)

module Id = struct
  external [@layout_poly] id : ('a : any). 'a -> 'a = "%opaque"
end
[%%expect.type {|
module Id :
  sig external id : ('a : any). 'a -> 'a = "%opaque" [@@layout_poly] end
|}]
;;

module M1 = ((Id : sig
  val id : layout_ x y. ('a : x). 'a -> 'a
end) : sig
  val id : layout_ x. ('a : x). 'a -> 'a
end)
[%%expect.error {|
File "_", line 1, characters 14-16:
Error: Signature mismatch:
       Modules do not match:
         sig
           external id : ('a : any). 'a -> 'a = "%opaque" [@@layout_poly]
         end
       is not included in
         sig val id : layout_ l l0. ('a : l). 'a -> 'a end
       Values do not match:
         external id : ('a : any). 'a -> 'a = "%opaque" [@@layout_poly]
       is not included in
         val id : layout_ l l0. ('a : l). 'a -> 'a
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The type 'b is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_2>", line 1, characters 2-42: Expected declaration
       File "<phrase_1>", line 1, characters 2-63: Actual declaration
|}];;
(M1.id 42, M1.id #3.14 |> to_float)
[%%expect.error {|
File "_", line 1, characters 1-3:
Error: Unbound module M1
|}]
;;

(** Subtyping coercions on first-class modules with layout-polymorphic items **)

module type M_ab = sig val poly_ f : 'a -> 'b end
[%%expect.type {|
module type M_ab = sig val poly_ f : 'a -> 'b end
|}]
module type M_aa = sig val poly_ f : 'a -> 'a end
[%%expect.type {|
module type M_aa = sig val poly_ f : 'a -> 'a end
|}]
module type M_aF = sig val poly_ f : ('b : float64). 'a -> 'b end
[%%expect.type {|
module type M_aF = sig val poly_ f : ('b : float64). 'a -> 'b end
|}]
module type M_FF = sig val f : ('a : float64). 'a -> 'a end
[%%expect.type {|
module type M_FF = sig val f : ('a : float64). 'a -> 'a end
|}]
module type M_aa' = sig val f : layout_ x y. ('a : x separable non_null). 'a -> 'a end
[%%expect.type {|
module type M_aa' =
  sig val f : layout_ l l0. ('a : l separable non_null). 'a -> 'a end
|}]
;;

let f x = (x : (module M_ab) :> (module M_aa))
[%%expect.error {|
File "_", line 1, characters 10-46:
Error: Type (module M_ab) is not a subtype of (module M_aa)
       The two first-class module types differ by a coercion of
       kind templates.
|}]
;;
