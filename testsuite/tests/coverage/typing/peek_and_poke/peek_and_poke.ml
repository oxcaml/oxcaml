(* TEST
 flags = "-extension layouts_beta -extension small_numbers_beta";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/peek_and_poke/peek_and_poke.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, compiled with
   ocamlopt.opt. *)

external f64_equal : float# -> float# -> bool = "%float#_ordered_and_equal"
type ('a : any) t = nativeint_u

external read : ('a : any mod external_). 'a t -> 'a = "%peek" [@@layout_poly]
