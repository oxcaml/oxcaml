(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 flags = "-i";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/functor_parameter_submodule_native.ml. *)

(* A functor parameter can't be aliased: the submodule [N] gets the
   parameter's module type, strengthened, and its type [t] is [X.t]. The
   unit is compiled, then its signature is printed. *)
module type S = sig type t end
module F (X : S) = struct module N = X end
