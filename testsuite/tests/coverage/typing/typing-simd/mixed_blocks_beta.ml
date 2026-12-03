(* TEST
 flags = "-extension simd_beta";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-simd/mixed_blocks_beta.ml, an expect test. *)

(* Records and constructors can mix values with unboxed 512-bit vectors and
   masks. *)
type r = { v : int8x64#; m : mask#; i : int }
[%%expect.type {|
type r = { v : int8x64#; m : mask#; i : int; }
|}]


type v = A of int8x64# * int | B of mask# * int
[%%expect.type {|
type v = A of int8x64# * int | B of mask# * int
|}]

