(* TEST
   flags = " -typing-recovery";
   flat-float-array;
   setup-ocamlc.opt-build-env;
   ocamlc_opt_exit_status = "2";
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/erroneous_abbreviation_separability.ml. *)

(* An abbreviation of an erroneous type is as separable as an abstract type:
   its parameter must be deeply separable. *)
type 'a t = 'a toto
type e = E : 'a t -> e [@@unboxed]
