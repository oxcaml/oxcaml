(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-private/coercion_of_private_row_to_its_expansion.ml, an expect test. *)

(* A private row type [t] is a subtype of its own expansion, whose row is
   [t]'s abstract row. The constraint on ['a r] gives [r]'s parameter the
   expansion of [t]. *)

type t = private [> `A]
[%%expect.type {|
type t = private [> `A ]
|}]
type 'a r = 'a constraint t = [> `A] as 'a
[%%expect.type {|
type 'a r = 'a constraint 'a = t
|}]
let f (x : t) = (x : t :> _ r)
[%%expect.type {|
val f : t -> t r
|}]

