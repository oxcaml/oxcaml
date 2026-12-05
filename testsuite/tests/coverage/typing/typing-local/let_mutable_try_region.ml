(* TEST
 flags = "-extension let_mutable";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-local/let_mutable_try_region.ml: the items of
   it that reach code in typing/ that no other coverage test reaches, compiled
   with ocamlopt.opt. *)

type r = { mutable a : int }

let[@inline never] get (r : r @ local) = r.a

let[@inline never] f n =
  let mutable x = { a = 1 } in
  (try
     x <- { a = n };
     raise Exit
   with Exit -> ());
  let y = { a = 0 } in
  get x + get y
