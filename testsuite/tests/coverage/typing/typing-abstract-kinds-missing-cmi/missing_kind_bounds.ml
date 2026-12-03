(* TEST
 readonly_files = "missing_kind_lib.ml missing_kind_user.ml";
 setup-ocamlopt.opt-build-env;
 module = "missing_kind_lib.ml";
 ocamlopt.opt;
 module = "missing_kind_user.ml";
 ocamlopt.opt;
 (* Remove the cmi defining the kind. *)
 script = "rm -f missing_kind_lib.cmi";
 script;
 flags += " -I ocamlopt.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds-missing-cmi/missing_kind_bounds.ml, an expect test. *)



(* [Missing_kind_user.t] has the abstract kind [Missing_kind_lib.k], whose
   .cmi file is missing: it may stand for a type of any kind, so it bounds
   nothing. *)
type r : immutable_data = { x : Missing_kind_user.t }
[%%expect.error {|
File "_", line 1, characters 0-53:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because Missing_kind_user.t is not mod forkable unyielding many
                 stateless immutable.
|}]

