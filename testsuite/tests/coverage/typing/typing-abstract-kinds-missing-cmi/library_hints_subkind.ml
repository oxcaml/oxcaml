(* TEST
 flags = "-no-ikinds -w -181";
 readonly_files = "location.ml foo__.ml hints_kinds.ml hints_sub.ml";
 setup-ocamlopt.opt-build-env;
 module = "location.ml";
 ocamlopt.opt;
 module = "foo__.ml";
 ocamlopt.opt;
 module = "hints_kinds.ml";
 ocamlopt.opt;

 (* Remove the cmis defining the kinds. *)
 script = "rm -f location.cmi location.cmx location.o \
                 foo__.cmi foo__.cmx foo__.o";
 script;

 (* Same as [library_hints_intersection.ml], for a subkind check. *)
 module = "hints_sub.ml";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds-missing-cmi/library_hints_subkind.ml. *)
