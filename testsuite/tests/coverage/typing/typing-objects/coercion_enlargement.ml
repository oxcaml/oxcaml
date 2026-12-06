(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/coercion_enlargement.ml, an expect test. *)

(* A single coercion [(e :> t)] coerces from a type [t'] computed from [t] by
   enlarging it: object types are opened (and class types replaced by [#]
   types), polymorphic variants that are known to have some tags are allowed
   to have fewer. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]


(* A class whose methods return self: the enlarged type is [#r]. *)
class r = object (self) method m (x : int) = self end
[%%expect.type {|
class r : object ('a) method m : int -> 'a end
|}]
let f x = (x :> r)
[%%expect.type {|
val f : #r -> r
|}]


(* A class whose parameter is its self type: [c] is not an instance. *)
class ['a] p = object (_ : 'a) method m : 'a = assert false end
[%%expect.type {|
class ['a] p : object ('a) constraint 'a = < m : 'a; .. > method m : 'a end
|}]
let f x = (x :> c p)
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: This type c = < m : int > should be an instance of type
         'a p as 'a = < m : 'a >
       Type int is not compatible with type 'a p as 'a = < m : 'a >
       The method m has type int, but the expected method type was 'a p as 'a
|}]


(* A class whose parameter is an object type. *)
class ['a] p2 = object method m : 'a option = None end
[%%expect.type {|
class ['a] p2 : object method m : 'a option end
|}]
let f x = (x :> c p2)
[%%expect.type {|
val f : < m : #c option; .. > -> c p2
|}]


class ['a] p3 = object (self : 'a) method m : 'a list = [] end
[%%expect.type {|
class ['a] p3 :
  object ('a) constraint 'a = < m : 'a list; .. > method m : 'a list end
|}]
let f x = (x :> _ p3)
[%%expect.type {|
val f : < m : ('a p3 as 'a) list; .. > -> ('b p3 as 'b) p3
|}]


(* Abbreviations are only expanded a bounded number of times: [a3] isn't. *)
type a1 = < m : a2 > and a2 = < m : a3 > and a3 = < m : a4 > and a4 = < m : c >
[%%expect.type {|
type a1 = < m : a2 >
and a2 = < m : a3 >
and a3 = < m : a4 >
and a4 = < m : c >
|}]
let f x = (x :> a1)
[%%expect.type {|
val f : < m : < m : a3; .. >; .. > -> a1
|}]


(* Boxes of types that can't be enlarged. *)
let f x = (x :> int box)
[%%expect.type {|
val f : int box -> int box
|}]

