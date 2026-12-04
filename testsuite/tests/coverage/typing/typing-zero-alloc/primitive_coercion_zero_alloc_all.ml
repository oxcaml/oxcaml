(* TEST
 flags = "-flambda2-expert-shorten-symbol-names";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From
   testsuite/tests/typing-zero-alloc/primitive_coercion_zero_alloc_all.ml: the
   items of it that reach code in typing/ that no other coverage test reaches,
   compiled with ocamlopt.opt. *)

[@@@zero_alloc all]

module Allocating_primitive : sig
  val add : int32 -> int32 -> int32 (* Should error *)
end = struct
  external add : int32 -> int32 -> int32 = "%int32_add" (* Should error *)
end
