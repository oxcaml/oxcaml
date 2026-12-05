(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)

(* From testsuite/tests/typing-mode-polymorphism/gadts.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type _ t = A : bool t
[%%expect.type {|
type _ t = A : bool t
|}]

let id x = x
[%%expect.type {|
val id : 'a @ [< 'm] -> 'a @ [> 'm]
|}]

let refine (type output) (w : output t) =
  match w with
  | A -> (id : bool -> output)
[%%expect.type {|
val refine : 'output t @ 'm -> bool -> 'output
|}]


