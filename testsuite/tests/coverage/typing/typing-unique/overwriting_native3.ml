(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension-universe alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-unique/overwriting.ml (expect test): an item of
   it that reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: the compiler fails after type checking
   it (Location.todo_overwrite_not_implemented). *)

(***********************************)
(* Syntax to be supported later on *)

(* CR uniqueness: It would be nice for one of these two pieces of syntax to work.
   Currently these are syntax errors. *)

(*
let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo", ..) in
  x

let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo") in
  x

*)

(*******************************)
(* Overwriting inlined records *)
type constructor_update = Con of { x : string; y : string }

let update = function
  | (Con c) ->
    let x = Con (overwrite_ c with { x = "foo" }) in
    x
