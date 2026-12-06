(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/float_block_1.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, converted
   to oxpect. *)

let test =
  let rec x = print_endline "effect"; [| 1; 2; 3 |]
      and y = print_endline "effect"; [| 1.; 2.; 3. |]
  in
  assert (x = [| 1; 2; 3 |]);
  assert (y = [| 1.; 2.; 3. |]);
  ()
[%%expect.output {|
effect
effect
|}]
