(* TEST
 flags = "-extension simd_beta -extension layouts_beta";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-simd/mixed_records_bytecode.ml. *)

(* Records and constructors can store 256-bit and 512-bit vectors and masks
   flat. *)
(* CR-someday: this test compiles to bytecode because the native compiler
   (in the native toplevel, with [-extension simd_beta]) fails on the field
   accesses of [get_c] and [get_d], with fatal errors such as "pin:anon:K/29
   [%k1] is not in the work_list map". *)

type t = { a : int; b : int64x4#; c : int64x8#; d : mask# }
type u = A of int * int64x4# | B of int * int64x8# | C of int * mask#

let get_b (r : t) = r.b
let get_c (r : t) = r.c
let get_d (r : t) = r.d
let mk a b c d : t = { a; b; c; d }
let f = function A (_, _) -> 1 | B (_, _) -> 2 | C (_, _) -> 3

(* Modules can store them flat too. *)
let v4 : int64x4# = assert false
let v8 : int64x8# = assert false
let m : mask# = assert false
