(* TEST
 readonly_files = "a.ml b.ml uses_m.ml";
 setup-ocamlopt.opt-build-env;
 module = "a.ml";
 ocamlopt.opt;
 {
   (* [-open A.M] opens a submodule of a compilation unit. *)
   module = "b.ml";
   flags = "-open A.M";
   ocamlopt.opt;
 }{
   (* [-open-cmi a.cmi] opens the signature of [A] from its .cmi file. *)
   module = "uses_m.ml";
   flags = "-open-cmi a.cmi";
   ocamlopt.opt;
 }{
   (* An unbound module given to [-open] is an error, which typing recovery
      reports along with the others. *)
   module = "b.ml";
   flags = "-typing-recovery -open Unknown";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   check-ocamlopt.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-ocamlc-open/tool-ocamlopt-open.ml.
   Copies of a.ml, b.ml from testsuite/tests/tool-ocamlc-open. *)
