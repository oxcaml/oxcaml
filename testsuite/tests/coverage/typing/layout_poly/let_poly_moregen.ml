(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(* From testsuite/tests/layout_poly/let_poly_moregen.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

;;

(* CR-soon jbachurski: This is an error due to incomplete translation,
   indicating the inclusion check succeeded as expected. *)
(module struct
  let poly_ id x = x
end : Id)
[%%expect.error {|
File "_", line 2, characters 6-8:
Error: Unbound module type Id
|}]
;;

(module struct
  let id x = x
end : Id)
[%%expect.error {|
File "_", line 2, characters 6-8:
Error: Unbound module type Id
|}]
;;

(* Alternative construction with a product _sort_ *)

module Eq = struct
  let poly_ k x y =
    let ignore _ = () in
    ignore x; ignore y;
    x
end
[%%expect.type {|
module Eq : sig val k : layout_ l. ('a : l) ('b : l). 'a -> 'b -> 'a end
|}]
;;

module type Id = module type of struct
  let poly_ id x =
    let _ = (fun a b -> Eq.k #(a, b) x) in
    x
end
[%%expect.type {|
module type Id =
  sig val id : layout_ l l0. ('a : l & l0). 'a -> 'a @@ stateless end
|}]
;;

(* CR-soon jbachurski: This is an error due to incomplete translation,
   indicating the inclusion check succeeded as expected. *)
(module struct
  let poly_ id x = x
end : Id)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Coercing this module constructs a new layout-polymorphic value,
       which is not supported yet.
|}]
;;

(module struct
  let id x = x
end : Id)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Signature mismatch:
       Modules do not match: sig val id : 'a -> 'a end is not included in Id
       Values do not match:
         val id : 'a -> 'a
       is not included in
         val id : layout_ l l0. ('a : l & l0). 'a -> 'a @@ stateless
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The type 'b is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_3>", line 1, characters 12-14: Expected declaration
       File "<phrase_5>", line 1, characters 6-8: Actual declaration
|}]
;;

(** Product layout with one polymorphic component **)

module type Id = module type of struct
  let poly_ id (x : (_ : value & any)) = x
end
[%%expect.type {|
module type Id =
  sig val id : layout_ l. ('a : value & l). 'a -> 'a @@ stateless end
|}]
