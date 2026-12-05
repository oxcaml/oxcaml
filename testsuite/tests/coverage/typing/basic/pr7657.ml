(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/basic/pr7657.ml: the items of it that reach code in
   typing/ that no other coverage test reaches, compiled with ocamlopt.opt. *)

let foo g () = g 1; ()
let f1 ?x y = print_endline "f1"

let () =
  try foo (raise Exit; f1); print_endline "FAIL"
  with Exit -> print_endline "OK"
