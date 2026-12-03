(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/function_type_jkind_error.ml. *)

(* A function whose type constraint is a type variable whose kind does not
   allow functions. With typing recovery, the arity of the function is
   checked against its type afterwards, as it has a GADT parameter. *)

(* CR-someday: the error message has an empty first line instead of saying
   which type was expected. *)

type (_, _) eq = Refl : ('a, 'a) eq
let f (type a) : (a, int) eq -> ('r : immediate) = fun Refl x -> x
