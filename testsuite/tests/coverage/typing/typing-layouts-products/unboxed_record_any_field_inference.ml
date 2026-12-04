(* TEST
 flags = "-Oclassic -O3";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From
   testsuite/tests/typing-layouts-products/unboxed_record_any_field_inference.ml:
   the items of it that reach code in typing/ that no other coverage test
   reaches, compiled with ocamlopt.opt. *)

type ('a : any) with_id =
  #{ id : int
   ; value : 'a
   }

type t =
  #{ foo : int
   ; bar : string
   }

(* Wildcard annotation: the payload's sort is discovered from the body. *)
let f (#{ id; value = t } : _ with_id) = id, t.#foo, t.#bar
