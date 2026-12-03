(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/implicit-types/implicit_kind_conflicts.ml, an expect test. *)

(* A kind annotation on a type variable that has an implicit kind must
   agree with it. *)

[@@@implicit_kind: ('a : bits64)]

type ('a : value) t1
[%%expect.type {|
type 'a t1
|}]


type ('a : bits64) t2
[%%expect.type {|
type ('a : bits64) t2
|}]


type t3 = (int as ('a : value)) list
[%%expect.type {|
type t3 = int list
|}]


let f (x : (_ as ('a : bits64))) = ()
[%%expect.type {|
val f : ('a : bits64). 'a -> unit
|}]

