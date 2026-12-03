(* TEST
 readonly_files = "variance_original.ml variance_middle.ml";
 setup-ocamlc.opt-build-env;
 module = "variance_original.ml";
 ocamlc.opt;
 module = "variance_middle.ml";
 ocamlc.opt;
 script = "rm -f variance_original.cmi";
 script;
 module = "variance_user.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/variance_user.ml. *)

(* The variance of a type whose interface is missing is unknown: the
   parameter of [c] only occurs in [Variance_original.t], which is
   covariant, but [c] is invariant. *)
class ['a] c (x : 'a) = object method m = Variance_middle.make x end
let f (o : [`A] c) = (o :> [`A | `B] c)
