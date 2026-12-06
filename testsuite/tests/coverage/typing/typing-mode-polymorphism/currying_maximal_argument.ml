(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-mode-polymorphism/currying_maximal_argument.ml, an expect test. *)

(* A function partially applied to an argument at the maximum of every
   comonadic axis is itself at that maximum: the mode of [f x] is bounded below
   by [local once stateful] (which imply [nonportable], [yielding] and
   [unforkable]). The rest of the output records the current printing. *)

let f (x @ local once nonportable yielding unforkable stateful) y = y
[%%expect.type {|
val f :
  'a @ [> local once nonportable unforkable yielding stateful] ->
  'b @ [< 'm] -> 'b @ [> 'm]
|}]

