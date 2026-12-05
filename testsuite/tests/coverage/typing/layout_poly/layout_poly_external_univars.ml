(* TEST
 flags = "-extension layout_poly_alpha";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/layout_poly_external_univars.ml, an expect test. *)

(* [@layout_poly] instantiates the sort of the [any] type variables of an
   external, including universal ones. *)

external f :
  ('a : any).
    (< m : ('b : any). 'b -> 'b > -> 'a) -> < m : ('b : any). 'b -> 'b > -> 'a
  = "%apply" [@@layout_poly]
[%%expect.type {|
external f :
  ('a : any).
    (< m : ('b : any). 'b -> 'b > -> 'a) ->
    < m : ('b : any). 'b -> 'b > -> 'a
  = "%apply" [@@layout_poly]
|}]
let g = f
[%%expect.type {|
val g : (< m : 'b. 'b -> 'b > -> 'a) -> < m : 'b. 'b -> 'b > -> 'a
|}]


external f' :
  ('a : any).
    (< m : ('b : value). 'b -> 'b > -> 'a) -> < m : ('b : value). 'b -> 'b > -> 'a
  = "%apply" [@@layout_poly]
[%%expect.type {|
external f' :
  ('a : any). (< m : 'b. 'b -> 'b > -> 'a) -> < m : 'b. 'b -> 'b > -> 'a
  = "%apply" [@@layout_poly]
|}]
let g' = f'
[%%expect.type {|
val g' : (< m : 'b. 'b -> 'b > -> 'a) -> < m : 'b. 'b -> 'b > -> 'a
|}]


(* It needs an [any] type variable. *)

kind_ k
external id : ('a : k). 'a -> 'a = "%identity" [@@layout_poly]
[%%expect.error {|
File "_", line 1, characters 14-32:
Error: [@layout_poly] on this external declaration has no
       effect. Consider removing it or adding a type
       variable for it to operate on.
|}]

