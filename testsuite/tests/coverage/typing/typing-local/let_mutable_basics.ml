(* TEST
 flags = "-extension let_mutable";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-local/let_mutable_basics.ml, an expect test. *)

(* A mutable variable can be assigned and read. *)
let sum n =
  let mutable x = 0 in
  for i = 1 to n do
    x <- x + i
  done;
  x
[%%expect.type {|
val sum : int -> int
|}]
let _ = sum 10
[%%expect.type {|

|}]


(* With a type constraint. *)
let f () =
  let mutable (x : int) = 1 in
  x <- 2;
  x
[%%expect.type {|
val f : unit -> int
|}]


(* A mutable variable that is never assigned is reported. *)
let g () =
  let mutable x = 1 in
  x
[%%expect.warn {|
File "_", line 1, characters 14-15:
Warning 186 [unmutated-mutable]: mutable variable x was never mutated.
|}]
[%%expect.type {|
val g : unit -> int
|}]


(* So is one that is never read. *)
let g () =
  let mutable x = 1 in
  x <- 2
[%%expect.warn {|
File "_", line 1, characters 14-15:
Warning 26 [unused-var]: variable x was mutated but never used.
|}]
[%%expect.type {|
val g : unit -> unit
|}]


(* A [let mutable] binding is non-expansive when its definition and body
   are, so the result can be generalized. *)
let h = let mutable x = 1 in fun y -> y
[%%expect.warn {|
File "_", line 1, characters 20-21:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.type {|
val h : 'a -> 'a
|}]


(* Only one variable can be bound by a [let mutable]. *)
let f () = let mutable x = 1 and y = 2 in x + y
[%%expect.error {|
File "_", line 1, characters 23-24:
Error: Mutable let bindings are not allowed as part of a `let .. and ..' group 
|}]


let f () = let mutable (x, y) = (1, 2) in x + y
[%%expect.error {|
File "_", line 1, characters 23-29:
Error: Only variables are allowed as the left-hand side of let mutable
|}]

