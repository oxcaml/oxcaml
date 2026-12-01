(* TEST
 flags = "-extension laws";
 expect;
*)

(* The type variables of the parameter annotations of a law _should_ stay
   polymorphic: neither weak type variables, type constraints, nor row variables
   (of open object, polymorphic variant, or class types) may instantiate them.
   *)

(* CR sspies: As this test demonstrates at the moment, this is not in fact the
    case. *)

module Weak = struct
  let r = ref []
  let get (_ : int) = !r
  law_? weak (x : 'a list) : get 0 = x
  law_? weak_instantiated (x : int list) : get 0 = x
end
[%%expect {|
module Weak :
  sig
    val r : int list ref
    val get : int -> int list
    law_? weak (x : int list) : (get (0)) = x
    law_? weak_instantiated (x : int list) : (get (0)) = x
  end
|}]

let weak_id = List.hd [fun x -> x]
law_? weak_variable (x : 'a) : weak_id x = x
[%%expect {|
val weak_id : '_weak1 -> '_weak1 = <fun>
law_? weak_variable (x : '_weak1) : (weak_id x) = x
|}]

type 'a constrained = 'a constraint 'a = int
law_? constrained (x : 'a constrained) (y : 'a) : x = y
[%%expect {|
type 'a constrained = 'a constraint 'a = int
law_? constrained (x : int constrained) (y : int) : x = y
|}]

type 'a constrained_list = 'a constraint 'a = 'b list
let use_int_list (_ : int list) = 0
law_? constraint_variable (x : 'a constrained_list) : use_int_list x = 0
[%%expect {|
type 'a constrained_list = 'a constraint 'a = 'b list
val use_int_list : int list -> int = <fun>
law_? constraint_variable (x : int list constrained_list) :
  (use_int_list x) = (0)
|}]

let use_obj (_ : < m : int; n : int >) = 1
law_? object_row (o : < m : int; .. >) : use_obj o = 1
[%%expect {|
val use_obj : < m : int; n : int > -> int = <fun>
law_? object_row (o : < m : int; n : int >) : (use_obj o) = (1)
|}]

law_? object_row_alias (o : < m : int; .. > as 'a) : use_obj o = 1
[%%expect {|
law_? object_row_alias (o : < m : int; n : int >) : (use_obj o) = (1)
|}]

let use_variant (_ : [ `A | `B ]) = 1
law_? variant_row (v : [> `A ]) : use_variant v = 1
[%%expect {|
val use_variant : [ `A | `B ] -> int = <fun>
law_? variant_row (v : [ `A | `B ]) : (use_variant v) = (1)
|}]

law_? variant_upper (v : [< `A | `B ]) : 1 = 1
[%%expect {|
law_? variant_upper (v : [< `A | `B ]) : (1) = (1)
|}]

type 'a open_v = [> `A ] as 'a
law_? aliased_variant_row (v : 'a open_v) : use_variant v = 1
[%%expect {|
type 'a open_v = 'a constraint 'a = [> `A ]
law_? aliased_variant_row (v : [ `A | `B ] open_v) : (use_variant v) = (1)
|}]

let use_open_variant (_ : [> `A ]) = true
law_? clause_open_variant (v : 'a) : use_open_variant v
[%%expect {|
val use_open_variant : [> `A ] -> bool = <fun>
Line 2, characters 31-33:
2 | law_? clause_open_variant (v : 'a) : use_open_variant v
                                   ^^
Error: The type variable "'a" of the law parameters stands for "[> `A ]".
       Write that type in the annotation instead.
|}]

class c = object method m = 1 end
let use_c (_ : c) = true
law_? class_row (o : #c) : 1 = 1
[%%expect {|
class c : object method m : int end
val use_c : c -> bool = <fun>
law_? class_row (o : #c) : (1) = (1)
|}]

law_? class_row_closed (o : #c) : use_c o
[%%expect {|
law_? class_row_closed (o : c) : use_c o
|}]

law_? closed_obj (o : < m : int >) : 1 = 1
law_? closed_poly_method (o : < m : 'a. 'a -> 'a >) : 1 = 1
law_? exact_variant (v : [ `A | `B ]) : 1 = 1
law_? float64_param (x : ('a : float64)) : 1 = 1
[%%expect {|
law_? closed_obj (o : < m : int >) : (1) = (1)
law_? closed_poly_method (o : < m : 'a. 'a -> 'a >) : (1) = (1)
law_? exact_variant (v : [ `A | `B ]) : (1) = (1)
law_? float64_param (x : ('a : float64)) : (1) = (1)
|}]
