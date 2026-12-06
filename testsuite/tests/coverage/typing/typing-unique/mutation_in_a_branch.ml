(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/mutation_in_a_branch.ml, an expect test. *)

(* A mutation in a branch of a conditional is recorded, and applies to the
   fields of the record that the condition reads too. This has no visible
   effect for now: a value whose tag a mutation might change can't be
   overwritten. *)

type r = { mutable x : int; y : bool }
[%%expect.type {|
type r = { mutable x : int; y : bool; }
|}]

let f (r : r) = if r.y then r.x <- 1 else ()
[%%expect.type {|
val f : r -> unit
|}]


let f (r : r) = match r.y with true -> r.x <- 1 | false -> ()
[%%expect.type {|
val f : r -> unit
|}]

