(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

module M = struct end

module N = M (struct end)

module type S = module type of Unbound (struct end)

module F (X : sig type t end) = struct type t = X.t end

type t = F(M).t

let x : int = "not an int"

(* From testsuite/tests/typing-recovery/functor_application.ml, compiled with
   the native compiler rather than the bytecode one, so that the compiler
   records its coverage. Copies of functor_application.compilers.reference
   from there. *)
