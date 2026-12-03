(* TEST
 flags = "-extension let_mutable";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-local/let_mutable_under_locks.ml, an expect test. *)

(* A mutable variable can be used in a loop and in an exclave, but not in a
   closure. *)

let f () =
  let mutable x = 0 in
  for i = 1 to 3 do x <- x + i done;
  x
[%%expect.type {|
val f : unit -> int
|}]


let f () =
  let mutable x = 0 in
  exclave_ (x <- 1; x)
[%%expect.type {|
val f : unit -> int @ local
|}]


let f () =
  let mutable x = 0 in
  let g () = x <- 1 in
  g ();
  x
[%%expect.warn {|
File "_", line 1, characters 14-15:
Warning 26 [unused-var]: unused variable x.
File "_", line 2, characters 6-7:
Warning 26 [unused-var]: unused variable g.
|}]
[%%expect.error {|
File "_", line 2, characters 13-19:
Error: Mutable variable cannot be used inside a function (at file "<phrase_2>", line 2, characters 8-19).
|}]


let f () =
  let mutable x = 0 in
  object method m = x end
[%%expect.warn {|
File "_", line 1, characters 14-15:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 2, characters 20-21:
Error: Mutable variable cannot be used inside an object (at file "<phrase_3>", line 2, characters 2-25).
|}]

