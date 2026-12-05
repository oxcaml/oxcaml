(* TEST
 readonly_files = "recmod_kind_a.ml recmod_kind_b.ml recmod_variant_a.ml recmod_variant_b.ml";
 setup-ocamlopt.opt-build-env;
 module = "recmod_kind_a.ml";
 ocamlopt.opt;
 module = "recmod_kind_b.ml";
 ocamlopt.opt;
 module = "recmod_variant_a.ml";
 ocamlopt.opt;
 module = "recmod_variant_b.ml";
 ocamlopt.opt;
 script = "rm -f recmod_kind_a.cmi recmod_variant_a.cmi";
 script;
 flags += " -I ocamlopt.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds-missing-cmi/recursive_modules.ml, an expect test. *)



(* The check for cycles in the kinds of recursive modules follows a kind
   defined in a missing .cmi file. *)
module rec M : sig
  kind_ a = M.b
  include module type of Recmod_kind_b
end = M
[%%expect.type {|
module rec M : sig kind_ a = M.b kind_ b = Recmod_kind_a.k end
|}]


(* CR-someday: the checks of the types of recursive modules fail on a type
   whose manifest is defined in a missing .cmi file, instead of reporting an
   error. *)
(* Moved to recursive_modules_crash.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

