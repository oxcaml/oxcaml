(* TEST
 flags = "-extension layout_poly_alpha";
 readonly_files = "mli_with_dynamic_default.mli mli_with_static_default.mli \
                   mli_with_portable_default.mli";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 flags += " -opaque ";
 module = "mli_with_dynamic_default.mli";
 ocamlopt.opt;
 module = "mli_with_static_default.mli";
 ocamlopt.opt;
 module = "mli_with_portable_default.mli";
 ocamlopt.opt;
 flags += " -nocwd -Ix . ";
 module = "mli_top_modality_native.ml";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/mli_top_modality_native.ml.
   Copies of mli_with_dynamic_default.mli, mli_with_static_default.mli from testsuite/tests/layout_poly. *)

(* A module is static if its interface starts with a staticity modality:
   [@@ static] or [@@ dynamic], compiled by ocamlopt.opt. *)
module (Md @ static) = Mli_with_dynamic_default
module (Ms @ static) = Mli_with_static_default
