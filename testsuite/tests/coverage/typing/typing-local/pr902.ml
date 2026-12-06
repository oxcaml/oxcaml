(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-local/pr902.ml: the items of it that reach code
   in typing/ that no other coverage test reaches, compiled with ocamlopt.opt.
   *)

external opaque_identity : ('a[@local_opt]) -> ('a[@local_opt]) = "%opaque"

let f2 p () = p

let f1 () x : (unit -> (int * int) @ local) = exclave_
  (* This local allocation should end up in the caller's region, because
     we should have got here via one of the caml_applyL functions.  If the
     return mode of the second application in the expansion of the
     overapplication below is wrongly Heap, then caml_apply will be used
     instead, which will open its own region for this allocation. *)
  let p = stack_ (x, x) in
  ((opaque_identity f2) p) [@nontail]
