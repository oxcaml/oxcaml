(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/mixed-blocks/recursive_mixed_blocks_simd.ml: the items
   of it that reach code in typing/ that no other coverage test reaches,
   compiled with ocamlopt.opt. *)

external interleave_low_64 : int64x2# -> int64x2# -> int64x2#
  = "caml_vec128_unreachable" "caml_simd_vec128_interleave_low_64"
  [@@noalloc] [@@unboxed] [@@builtin]

external low_of : int64 -> int64x2#
  = "caml_vec128_unreachable" "caml_int64x2_low_of_int64"
  [@@noalloc] [@@unboxed] [@@builtin]

let of_i64s x y = interleave_low_64 (low_of x) (low_of y)

let expected = of_i64s 0x1234L 0x5678L
