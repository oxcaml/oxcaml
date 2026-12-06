(* TEST
 readonly_files = "pi_p.mli pi_q.mli pi_n.ml pi_m.ml pi_p_impl.ml pi_q_impl.ml \
   partial_instance.instantiate.reference";
 setup-ocamlc.opt-build-env;
 flags = "-as-parameter";
 module = "pi_p.mli";
 ocamlc.opt;
 module = "pi_q.mli";
 ocamlc.opt;
 flags = "-parameter Pi_q";
 module = "pi_n.ml";
 ocamlc.opt;
 flags = "-parameter Pi_p -parameter Pi_q";
 module = "pi_m.ml";
 ocamlc.opt;
 flags = "-as-argument-for Pi_p";
 module = "pi_p_impl.ml";
 ocamlc.opt;
 flags = "-as-argument-for Pi_q";
 module = "pi_q_impl.ml";
 ocamlc.opt;
 flags = "-parameter Pi_q -w -misplaced-attribute";
 module = "partial_instance.ml";
 ocamlc.opt;
 (* An instance can only be built for all of a module's parameters:
    [-parameter] doesn't make up for a missing argument. *)
 flags = "-instantiate -parameter Pi_q";
 module = "";
 program = "pi_m-Pi_p_impl.cmo";
 all_modules = "pi_m.cmo pi_p_impl.cmo";
 compiler_output2 = "partial_instance.instantiate.output";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference2 = "partial_instance.instantiate.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/basic/partial_instance.ml. *)

(* An instance that gives only some of a module's parameters, [Pi_p] of
   [Pi_m]: the modules that [Pi_m] uses and that only take the other
   parameter, [Pi_n], are unchanged. *)

module X = Pi_m(Pi_p)(Pi_p_impl) [@jane.non_erasable.instances]

let f (x : X.t) : Pi_p_impl.t * Pi_n.t = x

(* A complete instance: the alias to a submodule of [Pi_n] refers to the
   instance of [Pi_n] for both arguments, of which only [Pi_q] is used. *)

module Y =
  Pi_m(Pi_p)(Pi_p_impl)(Pi_q)(Pi_q_impl) [@jane.non_erasable.instances]

let g (y : Y.N_sub.t) : Pi_q_impl.t = y
