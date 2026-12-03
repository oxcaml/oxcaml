(* TEST
   flags = "-extension let_mutable";
   oxpect; *)

(* From testsuite/tests/parse-errors/let_mutable_misc.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Test 2: mutable and rec don't mix *)
let foo_2_1 () =
  let mutable rec x = 1 :: x in
  match x with
  | [] -> 0
  | _ :: _ -> 1
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: Mutable let bindings are not allowed to be recursive 
|}]
