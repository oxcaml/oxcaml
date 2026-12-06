(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-recmod/inconsistent_types.ml (expect test): an
   item of it that reaches code that no other test in stage 1 reaches, compiled
   with ocamlopt.opt, as oxpect can't run it: its error has no location in an
   item. *)

(* PR#12959  *)
module rec A: sig
  val x: 'a B.t -> unit
end = struct
  let x _ = ()
end
and B: sig
  type +'a t
end = struct
  type t
end
