(* TEST
 readonly_files = "qcu_self.mli qcu_self.ml qcu_param.mli qcu_param_user.ml";
 setup-ocamlopt.opt-build-env;
 flags = "-extension runtime_metaprogramming";
 module = "qcu_self.mli";
 ocamlopt.opt;
 module = "qcu_self.ml";
 ocamlopt.opt;
 flags = "-extension runtime_metaprogramming -as-parameter";
 module = "qcu_param.mli";
 ocamlopt.opt;
 flags = "-extension runtime_metaprogramming -parameter Qcu_param";
 module = "qcu_param_user.ml";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quoting_the_current_unit.ml. *)

(* A quote can refer to the compilation unit it is in, through its
   interface, and to the parameters of its unit. *)
