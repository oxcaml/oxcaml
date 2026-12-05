(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/function_cases_constraints.ml, an expect test. *)

(* A [function] can be the body of a function with a return type
   constraint, a coercion or modes. *)

type f = int -> int
[%%expect.type {|
type f = int -> int
|}]
class c = object method m () :> f = function x -> x end
[%%expect.type {|
class c : object method m : unit -> f end
|}]


let g () : (int -> int) @ portable = function x -> x
[%%expect.type {|
val g : unit -> (int -> int) @ portable
|}]

