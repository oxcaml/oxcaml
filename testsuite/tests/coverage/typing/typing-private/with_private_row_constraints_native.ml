(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-private/with_private_row_constraints.ml (expect test):
   an item of it that reaches code that no other test in stage 1 reaches,
   compiled with ocamlopt.opt, as oxpect can't run it: its error has no location
   in an item. *)

(* The parameters of the row type of the new definition are injective
   exactly when those of the type are (here, they are not: the parameter is
   phantom). *)
module type S = sig type 'a t = private [> `A ] end
module type T = S with type 'a t = private [> `A | `B ]
module M : T = struct type 'a t = [ `A | `B ] end
