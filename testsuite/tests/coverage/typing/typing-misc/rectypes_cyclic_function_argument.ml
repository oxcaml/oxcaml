(* TEST
 ocamlrunparam = "b=0";
 flags = "-rectypes";
 ocamlc_opt_exit_status = "2";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/rectypes_cyclic_function_argument.ml. *)

(* CR-someday: with [-rectypes], passing an argument whose expected type is a
   cyclic function type makes the type checker loop: loosening the modes of
   the expected function type does not terminate on cyclic types. This
   should be accepted. *)

let f (g : ('b -> 'b) as 'b) = g g
