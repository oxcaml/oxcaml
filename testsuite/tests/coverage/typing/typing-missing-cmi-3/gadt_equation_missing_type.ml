(* TEST
 ocamlrunparam = "b=0";
 readonly_files = "hidden.ml reveal.ml";
 setup-ocamlc.opt-build-env;
 module = "hidden.ml";
 ocamlc.opt;
 module = "reveal.ml";
 ocamlc.opt;
 script = "rm -f hidden.cmi";
 script;
 module = "gadt_equation_missing_type.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference = "${test_source_directory}/gadt_equation_missing_type.compilers.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/gadt_equation_missing_type.ml. *)

(* [Reveal.t] is [Hidden.t], and the cmi of [Hidden] is missing. Matching
   [Refl] needs to know whether [Hidden.t] and [int -> int] are compatible.
   CR-someday: the compiler crashes with [Not_found] (looking up the
   declaration of [Hidden.t] in [Ctype.is_aliasable_ty]); it should treat
   [Hidden.t] as possibly compatible, or report the missing cmi. *)
let i (w : (Reveal.t, int -> int) Reveal.eq) = match w with Refl -> ()
