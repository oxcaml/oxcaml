(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-local/exclave.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let foo x =
  let y @ local = "foo" in
  let z = exclave_ Some y in
  z
[%%expect.warn {|
File "_", line 1, characters 6-7:
Warning 26 [unused-var]: unused variable y.
File "_", line 2, characters 6-7:
Warning 26 [unused-var]: unused variable z.
|}]
[%%expect.error {|
File "_", line 2, characters 10-25:
Error: Exclave expression should only be in tail position of the current region.
|}]
