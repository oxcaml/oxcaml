(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-mode-polymorphism/lazy_printing.ml, an expect test. *)

(* The mode of a lazy value is bounded by the closure ([close(...)]) of the
   modes of what it captures. This records the current printing, which is
   experimental: the bounds are not simplified. *)

let foo x = lazy x
[%%expect.type {|
val foo :
  'a @ [< 'm & 'n & global forkable unyielding] ->
  'a lazy_t @ [> close('m) mod many portable | close('n) mod many portable | 'm | 'n mod many portable]
|}]


let foo x = lazy (fun () -> x)
[%%expect.type {|
val foo :
  'a @ [< 'm & global forkable unyielding] ->
  (unit @ 'n -> 'a @ [> 'm]) lazy_t @ [> close('m) | close('m) mod many portable]
|}]

