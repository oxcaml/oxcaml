(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(** layout-polymorphic identity **)

module type Id = sig
  val poly_ id : 'a -> 'a
end;;
[%%expect.type {|
module type Id = sig val poly_ id : 'a -> 'a end
|}];;

(module struct
  let poly_ id x = x
end : Id)
[%%expect.type {|
- : (module Id)
|}];;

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
         val poly_ id : 'a -> 'a
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The type 'b is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_1>", line 1, characters 2-25: Expected declaration
       File "<phrase_3>", line 1, characters 6-8: Actual declaration
|}]
[%%expect.type {|
|}];;

(module struct
  let id (x : (_ : value)) = x
end : Id)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Signature mismatch:
       Modules do not match: sig val id : 'a -> 'a end is not included in Id
       Values do not match:
         val id : 'a -> 'a
       is not included in
         val poly_ id : 'a -> 'a
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The kind of 'a is value
         because of the definition of id at file "<phrase_1>", line 1, characters 2-25.
       But the kind of 'a must be a subkind of value
         because of the definition of id at file "<phrase_4>", line 1, characters 9-30.
       File "<phrase_1>", line 1, characters 2-25: Expected declaration
       File "<phrase_4>", line 1, characters 6-8: Actual declaration
|}]
[%%expect.type {|
|}];;

(** layout-polymorphic K combinator **)

module type K = sig
  val poly_ k : 'a -> 'b -> 'a
end
[%%expect.type {|
module type K = sig val poly_ k : 'a -> 'b -> 'a end
|}];;

(module struct
  let poly_ k x y = x
end : K)
[%%expect.type {|
- : (module K)
|}];;

(module struct
  let ignore _ = ()
  let poly_ k x y = ignore x; x
end : K)
[%%expect.error {|
File "_", lines 1-3, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig val ignore : 'a -> unit val poly_ k : 'a. 'a -> 'b -> 'a end
       is not included in
         K
       Values do not match:
         val poly_ k : 'a. 'a -> 'b -> 'a
       is not included in
         val poly_ k : 'a -> 'b -> 'a
       The type 'a -> 'b -> 'a is not compatible with the type 'c -> 'd -> 'c
       The type 'c is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_6>", line 1, characters 2-30: Expected declaration
       File "<phrase_8>", line 2, characters 12-13: Actual declaration
|}]
[%%expect.type {|
|}];;

(module struct
  let ignore _ = ()
  let poly_ k x y = ignore y; x
end : K)
[%%expect.error {|
File "_", lines 1-3, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig val ignore : 'a -> unit val poly_ k : 'b. 'a -> 'b -> 'a end
       is not included in
         K
       Values do not match:
         val poly_ k : 'b. 'a -> 'b -> 'a
       is not included in
         val poly_ k : 'a -> 'b -> 'a
       The type 'a -> 'b -> 'a is not compatible with the type 'a -> 'c -> 'a
       The type 'c is layout polymorphic, 
       but 'b is not layout polymorphic.
       File "<phrase_6>", line 1, characters 2-30: Expected declaration
       File "<phrase_9>", line 2, characters 12-13: Actual declaration
|}]
[%%expect.type {|
|}];;

(module struct
  let k x y = x
end : K)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig val k : 'a -> 'b -> 'a end
       is not included in
         K
       Values do not match:
         val k : 'a -> 'b -> 'a
       is not included in
         val poly_ k : 'a -> 'b -> 'a
       The type 'a -> 'b -> 'a is not compatible with the type 'c -> 'd -> 'c
       The type 'c is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_6>", line 1, characters 2-30: Expected declaration
       File "<phrase_10>", line 1, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

(** partially layout-polymorphic K combinator **)

module type K = sig
  val k : layout_ x. ('a : x). 'a -> 'b -> 'a
end
[%%expect.type {|
module type K = sig val poly_ k : 'b. 'a -> 'b -> 'a end
|}];;

(* CR-soon jbachurski: This is an error due to incomplete translation,
   indicating the inclusion check succeeded as expected. *)
(module struct
  let poly_ k x y = x
end : K)
[%%expect.type {|
- : (module K)
|}];;

(module struct
  let ignore _ = ()
  let poly_ k x y = ignore x; x
end : K)
[%%expect.error {|
File "_", lines 1-3, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig val ignore : 'a -> unit val poly_ k : 'a. 'a -> 'b -> 'a end
       is not included in
         K
       Values do not match:
         val poly_ k : 'a. 'a -> 'b -> 'a
       is not included in
         val poly_ k : 'b. 'a -> 'b -> 'a
       The type 'a -> 'b -> 'a is not compatible with the type 'c -> 'd -> 'c
       The type 'c is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_12>", line 1, characters 2-45: Expected declaration
       File "<phrase_14>", line 2, characters 12-13: Actual declaration
|}]
[%%expect.type {|
|}];;

(module struct
  let ignore _ = ()
  let poly_ k x y = ignore y; x
end : K)
[%%expect.type {|
- : (module K)
|}];;

(module struct
  let k x y = x
end : K)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig val k : 'a -> 'b -> 'a end
       is not included in
         K
       Values do not match:
         val k : 'a -> 'b -> 'a
       is not included in
         val poly_ k : 'b. 'a -> 'b -> 'a
       The type 'a -> 'b -> 'a is not compatible with the type 'c -> 'd -> 'c
       The type 'c is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_12>", line 1, characters 2-45: Expected declaration
       File "<phrase_16>", line 1, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}];;

(** Product layout with polymorphic components **)

(* CR-soon jbachurski: This is a hack necessary to express a product layout
   containing a generic sort variable, because we currently cannot write
   [l & _] for [l] introduced by [layout_ l]. *)
module type Id = module type of struct
  let poly_ id (x : (_ : any & any)) = x
end;;
[%%expect.type {|
module type Id =
  sig val id : layout_ l l0. ('a : l & l0). 'a -> 'a @@ stateless end
|}];;

(* CR-soon jbachurski: This is an error due to incomplete translation,
   indicating the inclusion check succeeded as expected. *)
(module struct
  let poly_ id x = x
end : Id)
[%%expect.type {|
- : (module Id)
|}];;

(module struct
  let id x = x
end : Id)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           val id :
             ('a : '_representable_layout_4 & '_representable_layout_5).
               'a -> 'a
         end
       is not included in
         Id
       Values do not match:
         val id :
           ('a : '_representable_layout_4 & '_representable_layout_5).
             'a -> 'a
       is not included in
         val id : layout_ l l0. ('a : l & l0). 'a -> 'a @@ stateless
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The type 'b is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_18>", line 1, characters 12-14: Expected declaration
       File "<phrase_20>", line 1, characters 6-8: Actual declaration
|}]
[%%expect.type {|
|}];;

(* Alternative construction with a product _sort_ *)

module Eq = struct
  let poly_ k x y =
    let ignore _ = () in
    ignore x; ignore y;
    x
end
[%%expect.type {|
module Eq : sig val k : layout_ l. ('a : l) ('b : l). 'a -> 'b -> 'a end
|}];;

module type Id = module type of struct
  let poly_ id x =
    let _ = (fun a b -> Eq.k #(a, b) x) in
    x
end
[%%expect.type {|
module type Id =
  sig val id : layout_ l l0. ('a : l & l0). 'a -> 'a @@ stateless end
|}];;

(* CR-soon jbachurski: This is an error due to incomplete translation,
   indicating the inclusion check succeeded as expected. *)
(module struct
  let poly_ id x = x
end : Id)
[%%expect.type {|
- : (module Id)
|}];;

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
       File "<phrase_22>", line 1, characters 12-14: Expected declaration
       File "<phrase_24>", line 1, characters 6-8: Actual declaration
|}]
[%%expect.type {|
|}];;

(** Product layout with one polymorphic component **)

module type Id = module type of struct
  let poly_ id (x : (_ : value & any)) = x
end;;
[%%expect.type {|
module type Id =
  sig val id : layout_ l. ('a : value & l). 'a -> 'a @@ stateless end
|}];;

(* CR-soon jbachurski: This is an error due to incomplete translation,
   indicating the inclusion check succeeded as expected. *)
(module struct
  let poly_ id x = x
end : Id)
[%%expect.type {|
- : (module Id)
|}];;

(module struct
  let poly_ id (x : (_ : any & value)) = x
end : Id)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig val id : layout_ l. ('a : l & value). 'a -> 'a end
       is not included in
         Id
       Values do not match:
         val id : layout_ l. ('a : l & value). 'a -> 'a
       is not included in
         val id : layout_ l. ('a : value & l). 'a -> 'a @@ stateless
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The layout of 'a is value & value_or_null
         because of the definition at file "<phrase_26>", line 1, characters 15-42.
       But the layout of 'a must be a sublayout of value_or_null & value
         because of the definition at file "<phrase_28>", line 1, characters 15-42.
       File "<phrase_26>", line 1, characters 12-14: Expected declaration
       File "<phrase_28>", line 1, characters 12-14: Actual declaration
|}]
[%%expect.type {|
|}];;

(module struct
  let poly_ id (x : (_ : value & any)) = x
end : Id)
[%%expect.type {|
- : (module Id)
|}];;

(** Product _type_ with one polymorphic component **)

module type Id = sig
  val poly_ id : #('a * int) -> #('a * int)
end
[%%expect.type {|
module type Id = sig val poly_ id : #('a * int) -> #('a * int) end
|}];;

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
[%%expect.type {|
- : (module Id)
|}];;

(module struct
  let id x = x
end : Id)
[%%expect.error {|
File "_", lines 1-2, characters 8-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           val id :
             ('a : '_representable_layout_7 & '_representable_layout_8).
               'a -> 'a
         end
       is not included in
         Id
       Values do not match:
         val id :
           ('a : '_representable_layout_7 & '_representable_layout_8).
             'a -> 'a
       is not included in
         val poly_ id : #('a * int) -> #('a * int)
       The type 'a -> 'a is not compatible with the type
         #('b * int) -> #('b * int)
       The type #('b * int) is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_31>", line 1, characters 2-43: Expected declaration
       File "<phrase_33>", line 1, characters 6-8: Actual declaration
|}]
[%%expect.type {|
|}];;

(** Product layout with weakly- and generically-polymorphic components **)

(* Succeeds: the instantiation sets type of [a] to [int],
   and its layout was weakly polymorphic which was sufficient. *)
module Test (A : sig
  val choose : layout_ l. ('a : l) ('b : l). 'a -> 'b -> 'b
end @ static) = struct
  let id a = a

  module P = struct
    let poly_ f x a b = Eq.k x #(id a, b)
  end

  module S = struct
    let poly_ f x (a : int) b = Eq.k x #(a, b)
  end

  module Check : module type of S = P
end
[%%expect.type {|
module Test :
  functor
    (A : sig val choose : layout_ l. ('a : l) ('b : l). 'a -> 'b -> 'b end @ static)
    ->
    sig
      val id : 'a -> 'a
      module P :
        sig
          val f :
            layout_ l.
              ('a : value_or_null & l) 'b ('c : l). 'a -> 'b -> 'c -> 'a
        end
      module S :
        sig
          val f :
            layout_ l.
              ('a : value_or_null & l) ('b : l). 'a -> int -> 'b -> 'a
            @@ stateless
        end
      module Check :
        sig
          val f :
            layout_ l.
              ('a : value_or_null & l) ('b : l). 'a -> int -> 'b -> 'a
            @@ stateless
        end
    end
|}];;

(** Multiple errors **)

module type Id = sig val poly_ id : 'a -> 'a end
module M = (struct let id (x : ('a : any mod portable)) = x end : Id)
[%%expect.error {|
File "_", line 1, characters 12-63:
Error: Signature mismatch:
       Modules do not match: sig val id : 'a -> 'a end is not included in Id
       Values do not match:
         val id : 'a -> 'a
       is not included in
         val poly_ id : 'a -> 'a
       The type 'a -> 'a is not compatible with the type 'b -> 'b
       The type 'b is layout polymorphic, 
       but 'a is not layout polymorphic.
       File "<phrase_37>", line 1, characters 21-44: Expected declaration
       File "<phrase_38>", line 1, characters 23-25: Actual declaration
|}]
[%%expect.type {|
|}];;
