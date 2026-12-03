(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-labeled-tuples/labeled_tuple_patterns.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Missing label *)
let f : (int * bar:int) -> int = fun (~foo, ~bar:bar) -> foo * 10 + bar
[%%expect.error {|
File "_", line 1, characters 37-53:
Error: This pattern was expected to match values of type int * bar:int,
       but it is missing an unlabeled component.
|}]

(* Wrong label *)
let f : (foo:int * foo':int) -> int =
   fun (~foo, ~bar:bar) -> foo * 10 + bar
[%%expect.error {|
File "_", line 1, characters 7-23:
Error: This pattern was expected to match values of type foo:int * foo':int,
       but it is missing a component with label foo'.
       Hint: use .. to ignore some components.
|}]

(* Reordering and partial matches *)
let lt = ~x:1, 2, ~y:3, ~z:4, 5, 6
[%%expect.type {|
val lt : x:int * int * y:int * z:int * int * int
|}]

(* Full match, in order *)
let matches =
  let ~x, k1, ~y, ~z, k2, k3 = lt in
  x, k1, y, z, k2, k3
[%%expect.type {|
val matches : int * int * int * int * int * int
|}]

(* Partial match all *)
let matches =
   let ~x, k1, ~y, ~z, k2, k3, .. = lt in
   x, k1, y, z, k2, k3
[%%expect.warn {|
File "_", line 1, characters 7-33:
Warning 75 [unnecessarily-partial-tuple-pattern]: This tuple pattern
  unnecessarily ends in .., as it explicitly matches all components of its
  expected type.
|}]
[%%expect.type {|
val matches : int * int * int * int * int * int
|}]

(* Non-principally known patterns *)
let f (z, (~y, ~x, ..)) = x, y, z
[%%expect.error {|
File "_", line 1, characters 10-22:
Error: Could not determine the type of this partial tuple pattern.
|}]
