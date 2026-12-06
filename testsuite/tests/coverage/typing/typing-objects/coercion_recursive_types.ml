(* TEST
 flags = "-rectypes";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/coercion_recursive_types.ml, an expect test. *)

(* Enlarging recursive types (see coercion_enlargement.ml) stops at the
   recursion. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]


let f x = (x :> ('a * c as 'a))
[%%expect.type {|
val f : ('a * c as 'a) * #c -> 'a
|}]


let f x = (x :> ((c -> 'a) list as 'a))
[%%expect.type {|
val f : (c -> ((c -> 'a) list as 'a)) list -> 'a
|}]


let f x = (x :> (c -> 'a list as 'a))
[%%expect.type {|
val f : (c -> ((c -> 'a as 'b) list as 'a)) -> 'b
|}]

