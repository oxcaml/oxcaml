(* TEST_BELOW
(* Blank lines added here to preserve locations. *)



*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-simd/vec512_bytecode.ml. *)

(* Code handling 512-bit vectors and masks compiles (to bytecode: the native
   backend can't compile these functions in this configuration). *)

external[@layout_poly] get : ('a : any mod separable).
  'a array -> int -> 'a = "%array_safe_get"

let f (x : int8x64#) = x
let g (x : mask#) = x
let h (a : int8x64# array) = get a 0

(* TEST
 flags = "-extension simd_beta";
 setup-ocamlc.opt-build-env;
 ocamlc.opt;
 check-ocamlc.opt-output;
*)
