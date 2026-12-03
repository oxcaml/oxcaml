(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/repr_types_comparison.ml, an expect test. *)

(* Comparisons of types under [(repr_ 'a). ...]. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
class d = object method m = 1 method n = 2 end
[%%expect.type {|
class d : object method m : int method n : int end
|}]
let g : ((repr_ 'a). 'a -> d) -> unit = fun _ -> ()
[%%expect.type {|
val g : ((repr_ 'a). 'a -> d) -> unit
|}]
let h = (g : ((repr_ 'a). 'a -> d) -> unit :> ((repr_ 'a). 'a -> c) -> unit)
[%%expect.error {|
File "_", line 1, characters 8-76:
Error: Type ((repr_ 'a). 'a -> d) -> unit is not a subtype of
         ((repr_ 'a). 'a -> c) -> unit
       Type 'a is not a subtype of 'a0
|}]


module M : sig val x : ((repr_ 'a). 'a -> unit) -> unit end =
  struct let x : ((repr_ 'a). 'a -> int) -> unit = fun _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-66:
Error: Signature mismatch:
       Modules do not match:
         sig val x : ((repr_ 'a). 'a -> int) -> unit end
       is not included in
         sig val x : ((repr_ 'a). 'a -> unit) -> unit end
       Values do not match:
         val x : ((repr_ 'a). 'a -> int) -> unit
       is not included in
         val x : ((repr_ 'a). 'a -> unit) -> unit
       The type ((repr_ 'a). 'a -> int) -> unit
       is not compatible with the type ((repr_ 'a). 'a -> unit) -> unit
       Type int is not compatible with type unit
       File "<phrase_4>", line 1, characters 15-55: Expected declaration
       File "<phrase_4>", line 1, characters 13-14: Actual declaration
|}]


type _ t =
  | A : [`X of ((repr_ 'a). 'a -> unit) -> unit] t
  | B : [`X of ((repr_ 'a). 'a -> int) -> unit] t
[%%expect.type {|
type _ t =
    A : [ `X of ((repr_ 'a). 'a -> unit) -> unit ] t
  | B : [ `X of ((repr_ 'a). 'a -> int) -> unit ] t
|}]
let f : [`X of ((repr_ 'a). 'a -> unit) -> unit] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of ((repr_ 'a). 'a -> unit) -> unit ] t -> unit
|}]


module M : sig type t = ((repr_ 'a). 'a -> unit) -> unit end =
  struct type t = ((repr_ 'a). 'a -> unit) -> unit end
[%%expect.type {|
module M : sig type t = ((repr_ 'a). 'a -> unit) -> unit end
|}]


class c' = object method c : ((repr_ 'a). 'a -> unit) -> unit = fun _ -> () end
[%%expect.type {|
class c' : object method c : ((repr_ 'a). 'a -> unit) -> unit end
|}]


type _ t =
  | A : [`X of ((repr_ 'a). 'a -> unit) -> unit] t
  | B : [`X of ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit] t
[%%expect.type {|
type _ t =
    A : [ `X of ((repr_ 'a). 'a -> unit) -> unit ] t
  | B : [ `X of ((repr_ 'a) (repr_ 'b). 'a -> 'b -> unit) -> unit ] t
|}]
let f : [`X of ((repr_ 'a). 'a -> unit) -> unit] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of ((repr_ 'a). 'a -> unit) -> unit ] t -> unit
|}]

