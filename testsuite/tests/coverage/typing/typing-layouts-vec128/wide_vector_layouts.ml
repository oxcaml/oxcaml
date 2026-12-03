(* TEST
 flags = "-extension simd_beta";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-vec128/wide_vector_layouts.ml, an expect test. *)

(* The layouts of the unboxed versions of the 256- and 512-bit vector types and
   of [mask], as error messages print them: they are not values. *)

type t = int64x4# list
[%%expect.type {|
type t = int64x4# list
|}]


type t = int64x8# list
[%%expect.type {|
type t = int64x8# list
|}]


type t = mask# list
[%%expect.type {|
type t = mask# list
|}]

