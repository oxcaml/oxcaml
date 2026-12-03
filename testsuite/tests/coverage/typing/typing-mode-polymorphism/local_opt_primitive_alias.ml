(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-mode-polymorphism/local_opt_primitive_alias.ml, an expect test. *)

(* A primitive with [@local_opt] arguments is polymorphic in locality only
   where it is applied: a value bound to it has the primitive's legacy type,
   which is printed without modes. *)

external app : (('a -> 'b)[@local_opt]) -> ('a[@local_opt]) -> ('b[@local_opt])
  = "%apply"
[%%expect.type {|
external app :
  ('a -> 'b [@local_opt]) -> ('a [@local_opt]) -> ('b [@local_opt])
  = "%apply"
|}]
let a = app
[%%expect.type {|
val a : ('a -> 'b) @ local -> 'a @ local -> 'b @ local
|}]


let applies_local (f @ local) = exclave_ a f 1
[%%expect.type {|
val applies_local :
  (int @ [> aliased nonportable stateful dynamic] ->
   'a @ [< global many uncontended forkable unyielding read_write]) @ [< many > local] ->
  'a @ [> local aliased nonportable unforkable yielding stateful dynamic]
|}]


let applies_local_with_the_primitive (f @ local) = exclave_ app f 1
[%%expect.type {|
val applies_local_with_the_primitive :
  (int @ 'm -> 'a @ [< 'n]) @ [> local] -> 'a @ [> 'n | local dynamic]
|}]

