(* TEST
 readonly_files = "missing_kind_defs.ml missing_kind_uses.ml";
 setup-ocamlc.opt-build-env;
 module = "missing_kind_defs.ml";
 ocamlc.opt;
 module = "missing_kind_uses.ml";
 ocamlc.opt;
 script = "rm -f missing_kind_defs.cmi";
 script;
 module = "unboxed_tuple_missing_kind.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference = "${test_source_directory}/unboxed_tuple_missing_kind.compilers.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds-missing-cmi/unboxed_tuple_missing_kind.ml. *)

(* [Missing_kind_uses.pair] returns an unboxed tuple whose first component
   has the kind [k_val], defined as [value] in missing_kind_defs.ml, whose
   cmi is missing. The kind is then unknown, so the argument's layout is
   reported as not representable. *)
let g x = Missing_kind_uses.pair x
