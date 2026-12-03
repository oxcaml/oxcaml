(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-local/local_opt_overapplication.ml, an expect test. *)

(* A primitive with a [@local_opt] result applied to more arguments than its
   arity, in tail position. *)

external id : ('a[@local_opt]) -> ('a[@local_opt]) = "%identity"
[%%expect.type {|
external id : ('a [@local_opt]) -> ('a [@local_opt]) = "%identity"
|}]
let f g x = id g x
[%%expect.type {|
val f : ('a -> 'b) -> 'a -> 'b
|}]

