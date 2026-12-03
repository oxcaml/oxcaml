(* TEST
 flags = "-w -12";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-local/or_pattern_variable_modes.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* A variable bound on both sides of an or-pattern has the join of its modes
   on the two sides, also when other variables of the pattern are bound
   outside the or-pattern. Here [b] is global on the left (the field [g] is
   global) and local on the right. *)

type r = { g : int ref @@ global; l : int ref }
[%%expect.type {|
type r = { g : int ref @@ global; l : int ref; }
|}]

let f (p @ local) = match p with
  | (a : int ref), ({ g = b; _ } | { l = b; _ }) -> b
[%%expect.type {|
val f : int ref * r @ local -> int ref @ local
|}]
