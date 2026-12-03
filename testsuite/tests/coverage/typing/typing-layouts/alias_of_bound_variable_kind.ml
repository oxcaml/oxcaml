(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/alias_of_bound_variable_kind.ml, an expect test. *)

(* An alias of a type variable already bound in the same type may annotate
   its kind, which must agree with what the variable's other uses require. *)

let f (x : 'b -> ('b as ('b : bits64))) = ()
[%%expect.type {|
val f : ('b : bits64). ('b -> 'b) -> unit
|}]


let f (x : 'b list -> ('b as ('b : bits64))) = ()
[%%expect.type {|
val f : ('b : bits64). ('b list -> 'b) -> unit
|}]

