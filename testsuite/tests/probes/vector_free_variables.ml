(* TEST
 modules = "vector_stubs.c";
 probes;
 arch_amd64;
 flags = "-extension simd_beta";
 {
   native;
 }{
   flags = "-extension simd_beta -O3";
   native;
 }{
   flags = "-extension simd_beta -no-probes-optimized";
   native;
 }
*)

(* Probe handlers can refer to variables of vector layouts. *)

external interleave_low_64 : int64x2# -> int64x2# -> int64x2#
  = "caml_vec128_unreachable" "caml_simd_vec128_interleave_low_64"
  [@@noalloc] [@@unboxed] [@@builtin]

external interleave_high_64 : int64x2# -> int64x2# -> int64x2#
  = "caml_vec128_unreachable" "caml_simd_vec128_interleave_high_64"
  [@@noalloc] [@@unboxed] [@@builtin]

external low_of : int64 -> int64x2#
  = "caml_vec128_unreachable" "caml_int64x2_low_of_int64"
  [@@noalloc] [@@unboxed] [@@builtin]

external low_to : int64x2# -> int64
  = "caml_vec128_unreachable" "caml_int64x2_low_to_int64"
  [@@noalloc] [@@unboxed] [@@builtin]

let[@inline never] of_ints x y =
  interleave_low_64 (low_of (Int64.of_int x)) (low_of (Int64.of_int y))

let high_to x = low_to (interleave_high_64 x x)

let to_string v = Printf.sprintf "(%Ld %Ld)" (low_to v) (high_to v)

(* A vector together with a scalar, in both orders. *)
let[@inline never] vector_then_int (v : int64x2#) (n : int) =
  [%probe "vector_then_int" ~enabled_at_init:true
    (Printf.printf "%s %d\n" (to_string v) n)]

let[@inline never] int_then_vector (n : int) (v : int64x2#) =
  [%probe "int_then_vector" ~enabled_at_init:true
    (Printf.printf "%d %s\n" n (to_string v))]

let () =
  vector_then_int (of_ints 1 2) 3;
  int_then_vector 4 (of_ints 5 6)

(* Enough vectors that the wrapper needs a stack check. *)
let[@inline never] many_vectors (g : int -> int64x2#) =
  let v0 = g 0 and v1 = g 1 and v2 = g 2 and v3 = g 3 and v4 = g 4
  and v5 = g 5 and v6 = g 6 and v7 = g 7 and v8 = g 8 and v9 = g 9
  and v10 = g 10 and v11 = g 11 and v12 = g 12 and v13 = g 13 and v14 = g 14
  and v15 = g 15 and v16 = g 16 in
  [%probe "many_vectors" ~enabled_at_init:true
    (print_endline
       (String.concat " "
          [ to_string v0; to_string v1; to_string v2; to_string v3;
            to_string v4; to_string v5; to_string v6; to_string v7;
            to_string v8; to_string v9; to_string v10; to_string v11;
            to_string v12; to_string v13; to_string v14; to_string v15;
            to_string v16 ]))]

let () = many_vectors (fun i -> of_ints i (i + 100))

(* 256-bit vectors. *)

external join : int64x2# -> int64x2# -> int64x4# = "%join_vec256"
external split : int64x4# -> #(int64x2# * int64x2#) = "%split_vec256"

let[@inline never] of_ints4 a b c d = join (of_ints a b) (of_ints c d)

let to_string4 v =
  let #(l, h) = split v in
  Printf.sprintf "(%s %s)" (to_string l) (to_string h)

let[@inline never] vector256_then_int (v : int64x4#) (n : int) =
  [%probe "vector256_then_int" ~enabled_at_init:true
    (Printf.printf "%s %d\n" (to_string4 v) n)]

let () = vector256_then_int (of_ints4 1 2 3 4) 5

(* More 256-bit vectors than there are vector registers. *)
let[@inline never] many_vectors256 (g : int -> int64x4#) =
  let v0 = g 0 and v1 = g 1 and v2 = g 2 and v3 = g 3 and v4 = g 4
  and v5 = g 5 and v6 = g 6 and v7 = g 7 and v8 = g 8 and v9 = g 9
  and v10 = g 10 and v11 = g 11 and v12 = g 12 and v13 = g 13 and v14 = g 14
  and v15 = g 15 and v16 = g 16 in
  [%probe "many_vectors256" ~enabled_at_init:true
    (print_endline
       (String.concat " "
          [ to_string4 v0; to_string4 v1; to_string4 v2; to_string4 v3;
            to_string4 v4; to_string4 v5; to_string4 v6; to_string4 v7;
            to_string4 v8; to_string4 v9; to_string4 v10; to_string4 v11;
            to_string4 v12; to_string4 v13; to_string4 v14; to_string4 v15;
            to_string4 v16 ]))]

let () = many_vectors256 (fun i -> of_ints4 i (i + 100) (i + 200) (i + 300))
