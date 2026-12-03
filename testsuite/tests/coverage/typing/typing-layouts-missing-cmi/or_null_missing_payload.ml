(* TEST
 readonly_files = "or_null_payload.ml or_null_wrapper.ml";
 setup-ocamlc.opt-build-env;
 module = "or_null_payload.ml";
 ocamlc.opt;
 module = "or_null_wrapper.ml";
 ocamlc.opt;
 script = "rm -f or_null_payload.cmi";
 script;
 module = "or_null_missing_payload.ml";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 compiler_reference =
   "${test_source_directory}/or_null_missing_payload.compilers.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-missing-cmi/or_null_missing_payload.ml. *)

(* [Or_null_wrapper.w] is [Or_null_payload.t or_null], and the cmi of
   [Or_null_payload] is missing. The kind of the payload is unknown, so the
   kind of [w] as a field is that of [_ or_null] itself: [value_or_null]. The
   declarations [r] and [s] are accepted, and the error on [u] shows that
   kind. *)
type r = { f : Or_null_wrapper.w }
type s = { g : #(Or_null_wrapper.w * int) }
type u : float64 = #{ h : Or_null_wrapper.w; i : int }
