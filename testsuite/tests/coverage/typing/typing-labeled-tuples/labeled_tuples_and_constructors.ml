(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-labeled-tuples/labeled_tuples_and_constructors.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Constructor with labeled arguments (disallowed) *)
type ('a, 'b) pair = Pair of 'a * 'b
[%%expect.type {|
type ('a, 'b) pair = Pair of 'a * 'b
|}]
let x = Pair (~x: 5, 2)
[%%expect.error {|
File "_", line 1, characters 8-23:
Error: Constructors cannot have labeled arguments.
       Consider using an inline record instead.
|}]

(* Labeled tuple pattern in constructor pattern, with the same arity as the
   constructor. This is intentionally disallowed. *)
let f = function
| Pair (~x:5, 2) -> true
| _ -> false
[%%expect.error {|
File "_", line 1, characters 2-16:
Error: Constructors cannot have labeled arguments.
       Consider using an inline record instead.
|}]
