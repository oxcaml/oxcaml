(* TEST
 flags = "-extension let_mutable";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-local/let_mutable_usage_warnings.ml, an expect test. *)

(* A mutable variable that is never mutated, or only mutated, or neither,
   gets a warning. *)

let f () = let mutable x = 3 in x + 1
[%%expect.warn {|
File "_", line 1, characters 23-24:
Warning 186 [unmutated-mutable]: mutable variable x was never mutated.
|}]
[%%expect.type {|
val f : unit -> int
|}]


let f () = let mutable x = 3 in x <- 4; 4
[%%expect.warn {|
File "_", line 1, characters 23-24:
Warning 26 [unused-var]: variable x was mutated but never used.
|}]
[%%expect.type {|
val f : unit -> int
|}]


let f () = let mutable x = 3 in 5
[%%expect.warn {|
File "_", line 1, characters 23-24:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.type {|
val f : unit -> int
|}]


(* Without the warnings, mutations aren't tracked. *)
let f () = let mutable x = 3 in x <- 4; x [@@warning "-26-27-186"]
[%%expect.type {|
val f : unit -> int
|}]

