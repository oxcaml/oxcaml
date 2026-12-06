(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/coercion_to_shadowed_class_type.ml, an expect test. *)

(* Coercing to a class type [c] accepts any object type with the methods of
   [c] (that is, [#c]). A type named [c] that shadows the class type is an
   ordinary closed object type: coercing to it also accepts any object type
   with its methods. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
let f x = (x :> c)
[%%expect.type {|
val f : #c -> c
|}]


type c = < m : int >
[%%expect.type {|
type c = < m : int >
|}]
let f x = (x :> c)
[%%expect.type {|
val f : < m : int; .. > -> c
|}]

