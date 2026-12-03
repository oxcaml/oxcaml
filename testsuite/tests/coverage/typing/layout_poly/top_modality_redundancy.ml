(* TEST
 flags = "-extension layout_poly_alpha";
 readonly_files = "top_static_modality.mli top_nonportable_modality.mli";
 setup-ocamlc.opt-build-env;
 module = "top_static_modality.mli";
 ocamlc.opt;
 module = "top_nonportable_modality.mli";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/top_modality_redundancy.ml. *)

(* A [@@ static] modality at the top of an interface is not redundant, as
   it makes the whole module static (see [top_static_modality.mli]), but it
   is redundant on an inner signature. Other identity modalities are
   redundant at the top of an interface too
   (see [top_nonportable_modality.mli]). *)
