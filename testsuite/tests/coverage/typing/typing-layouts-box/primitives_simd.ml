(* TEST
 flags = "-extension layouts_alpha -extension simd_beta";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-box/primitives_simd.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, compiled
   with ocamlopt.opt. *)

external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt]) = "%unbox" [@@layout_poly]

(* TESTING INVARIANT: boxing a value of type [t] produces a block with the same
   layout as a record with a single field of type [t], and unboxing gives back
   the original value. See [box_primitive.ml] and [unbox_primitive.ml]. *)

(* Only the header is compared; contents are read back through the record
   type, as in [box_primitive.ml]. *)
external int64_of_int64x2 : int64x2# -> int64
  = "caml_vec128_unreachable" "caml_int64x2_low_to_int64"
  [@@noalloc] [@@unboxed] [@@builtin]
external join_vec256 : int64x2# -> int64x2# -> int64x4# = "%join_vec256"
external split_vec256 : int64x4# -> #(int64x2# * int64x2#) = "%split_vec256"
let low (v : int64x2#) = int64_of_int64x2 v

type v128rec = { v128 : int64x2# }
