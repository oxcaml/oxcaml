(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/repr_arity.ml, an expect test. *)

(* Layout-polymorphic types [(repr_ 'a) ... . t] with different numbers of
   sort variables are different. *)

let f (g : ((repr_ 'a). 'a -> unit) -> unit) =
  (g : ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit)
[%%expect.error {|
File "_", line 1, characters 3-4:
Error: The value g has type ((repr_ 'a). 'a -> unit) -> unit
       but an expression was expected of type
         ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit
       Type (repr_ 'a). 'a -> unit is not compatible with type
         (repr_ 'a) (repr_ 'b). 'a -> 'b -> unit
|}]


module M : sig val f : ((repr_ 'a). 'a -> unit) -> unit end =
  struct let f (_ : (repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) = () end
[%%expect.error {|
File "_", line 1, characters 2-69:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit end
       is not included in
         sig val f : ((repr_ 'a). 'a -> unit) -> unit end
       Values do not match:
         val f : ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit
       is not included in
         val f : ((repr_ 'a). 'a -> unit) -> unit
       The type ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit
       is not compatible with the type ((repr_ 'a). 'a -> unit) -> unit
       Type (repr_ 'a) (repr_ 'b). 'a -> 'b -> unit
       is not compatible with type (repr_ 'a). 'a -> unit
       File "<phrase_1>", line 1, characters 15-55: Expected declaration
       File "<phrase_1>", line 1, characters 13-14: Actual declaration
|}]


module M : sig type t = ((repr_ 'a). 'a -> unit) -> unit end =
  struct type t = ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit end
[%%expect.error {|
File "_", line 1, characters 2-71:
Error: Signature mismatch:
       Modules do not match:
         sig type t = ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit end
       is not included in
         sig type t = ((repr_ 'a). 'a -> unit) -> unit end
       Type declarations do not match:
         type t = ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit
       is not included in
         type t = ((repr_ 'a). 'a -> unit) -> unit
       The type ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit
       is not equal to the type ((repr_ 'a). 'a -> unit) -> unit
       Type (repr_ 'a) (repr_ 'b). 'a -> 'b -> unit is not equal to type
         (repr_ 'a). 'a -> unit
       File "<phrase_2>", line 1, characters 15-56: Expected declaration
       File "<phrase_2>", line 1, characters 9-67: Actual declaration
|}]


let f (g : ((repr_ 'a). 'a -> unit) -> unit) =
  (g : ((repr_ 'a). 'a -> unit) -> unit
   :> ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit)
[%%expect.error {|
File "_", lines 1-2, characters 2-56:
Error: Type ((repr_ 'a). 'a -> unit) -> unit is not a subtype of
         ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit
       Type (repr_ 'a) (repr_ 'b). 'a -> 'b -> unit is not a subtype of
         (repr_ 'a). 'a -> unit
|}]


(* Coercions go through layout-polymorphic types. *)
class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
let f g = (g :> ((repr_ 'a). 'a -> c) -> unit)
[%%expect.type {|
val f : (((repr_ 'a). 'a -> c) -> unit) -> ((repr_ 'a). 'a -> c) -> unit
|}]


type t = < m : ((repr_ 'a). 'a -> int) -> unit >
[%%expect.type {|
type t = < m : ((repr_ 'a). 'a -> int) -> unit >
|}]
let f x = (x :> t)
[%%expect.type {|
val f : < m : ((repr_ 'a). 'a -> int) -> unit; .. > -> t
|}]

