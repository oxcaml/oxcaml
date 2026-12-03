(* TEST
 readonly_files = "saved_layout_poly_lib.mli";
 flags = "-extension layout_poly_alpha";
 setup-ocamlc.opt-build-env;
 module = "saved_layout_poly_lib.mli";
 ocamlc.opt;
 flags += " -I ocamlc.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/layout_poly/saved_layout_poly.ml, an expect test. *)

(* Layout-polymorphic values keep their types when saved in and loaded from
   an interface. *)



module type T = module type of Saved_layout_poly_lib
[%%expect.type {|
module type T =
  sig
    val poly_ id : 'a -> 'a
    val poly_ pair : 'a -> 'b -> #('a * 'b)
    val addressable : layout_ l. ('a : l addressable). 'a -> 'a
  end
|}]

