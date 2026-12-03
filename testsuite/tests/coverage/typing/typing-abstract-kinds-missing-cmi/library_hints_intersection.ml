(* TEST
 flags = "-no-ikinds -w -181";
 readonly_files = "location.ml foo__.ml hints_kinds.ml hints_inter.ml";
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

 (* Errors involving a kind whose .cmi file is missing suggest adding the
    library that contains it. The library name is guessed from the module
    name: [Foo__] is in [foo], and [Location] is in the compiler's own
    [ocamlcommon]. Kinds reached through an alias get hints too. *)
 module = "hints_inter.ml";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds-missing-cmi/library_hints_intersection.ml. *)
