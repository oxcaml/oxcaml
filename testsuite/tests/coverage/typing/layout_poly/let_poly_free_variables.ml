(* TEST
 flags = "-extension layout_poly_alpha -extension layouts_beta";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/let_poly_free_variables.ml, an expect test. *)

(* A [let poly_] function can refer to primitives, classes, and the instance
   variables and self of an enclosing object. *)

external to_float : float# -> float = "%box_float"
[%%expect.type {|
external to_float : float# -> float = "%box_float"
|}]
external ignore' : 'a -> unit = "%ignore"
[%%expect.type {|
external ignore' : 'a -> unit = "%ignore"
|}]
class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]


let x =
  let poly_ f x = ignore' (new c); x in
  (f 1, to_float (f #2.0))
[%%expect.type {|
val x : int * float
|}]


let o = object (self)
  val v = 1
  method get =
    let poly_ f x = ignore' self; (v, x) in
    let (a, b) = f #2.0 in
    (a, to_float b)
end
[%%expect.type {|
val o : < get : int * float >
|}]
let x = o#get
[%%expect.type {|
val x : int * float
|}]

