(* TEST
 flags = " -typing-recovery";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* An erroneous signature item is dropped, and the following items are
   checked. *)
module M : Unbound_module_type
type t = int
type t = bool
val x : t
