(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-toplevel/print_signature_items.ml, an expect test. *)

(* How the toplevel prints the items a phrase defines. *)

(* A phrase that defines nothing prints nothing. *)
open struct end
[%%expect.type {|

|}]


(* Constructors added to an extensible type in one phrase are printed
   together, followed by the phrase's other items. *)
type ('a, 'b) t = ..
[%%expect.type {|
type ('a, 'b) t = ..
|}]
type ('a, 'b) t += A | B of 'a
[%%expect.type {|
type ('a, 'b) t += A | B of 'a

|}]
let x = 1
[%%expect.type {|
val x : int
|}]


(* An abstract module type. *)
module type S
[%%expect.type {|
module type S
|}]


(* A variant type with some tags that must be present. *)
let f (x : [< `A | `B | `C > `A `B ]) = x
[%%expect.type {|
val f : ([< `A | `B | `C > `A `B ] as 'a) -> 'a
|}]

