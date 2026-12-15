[@@@ocaml.warnerror "+a-40-41-42"]

(* The loads and stores of the SIMD intrinsics are instructions with a memory
   operand by the time the vectorizer runs. It does not vectorize them, and it
   does not bring other stores together across one of them. *)

type void : void

type addr = nativeint_u

external malloc : addr -> addr = "" "malloc"

external load : addr -> (int64x2[@unboxed])
  = "" "caml_sse_vec128_load_unaligned"
[@@noalloc] [@@builtin]

external store : addr -> (int64x2[@unboxed]) -> void
  = "" "caml_sse_vec128_store_unaligned"
[@@noalloc] [@@builtin]

external low_of : int64 -> int64x2
  = "caml_vec128_unreachable" "caml_int64x2_low_of_int64"
[@@noalloc] [@@unboxed] [@@builtin]

external low_to : int64x2 -> int64
  = "caml_vec128_unreachable" "caml_int64x2_low_to_int64"
[@@noalloc] [@@unboxed] [@@builtin]

type s2 =
  { mutable f0 : int;
    mutable f1 : int
  }

(* Vectorized, with a load from [mem] in the block. *)
let[@opaque] copy_pairs_after_load (mem : addr) (a : s2) (b : s2) : int64 =
  let v = load mem in
  b.f0 <- a.f0;
  b.f1 <- a.f1;
  low_to v

(* Vectorized, with a store to [mem] in the block. *)
let[@opaque] copy_pairs_around_store (mem : addr) (a : s2) (b : s2) : unit =
  let x = a.f0 in
  let y = a.f1 in
  let _ : void = store mem (low_of 7L) in
  b.f0 <- x;
  b.f1 <- y

(* Not vectorized: the store to [mem] is between the two stores to [b]. *)
let[@opaque] copy_pairs_across_store (mem : addr) (a : s2) (b : s2) : unit =
  b.f0 <- a.f0;
  let _ : void = store mem (low_of 9L) in
  b.f1 <- a.f1

let print_s2 ppf (t : s2) = Format.fprintf ppf "{ f0 = %d ; f1 = %d }" t.f0 t.f1

let () =
  let mem = malloc #16n in
  let _ : void = store mem (low_of 42L) in
  let b = { f0 = 0; f1 = 0 } in
  let v = copy_pairs_after_load mem { f0 = 8; f1 = 96 } b in
  Format.printf "copy_pairs_after_load %Ld %a\n" v print_s2 b;
  let b = { f0 = 0; f1 = 0 } in
  copy_pairs_around_store mem { f0 = 5; f1 = -3 } b;
  Format.printf "copy_pairs_around_store %Ld %a\n"
    (low_to (load mem))
    print_s2 b;
  let b = { f0 = 0; f1 = 0 } in
  copy_pairs_across_store mem { f0 = 14; f1 = 27 } b;
  Format.printf "copy_pairs_across_store %Ld %a\n"
    (low_to (load mem))
    print_s2 b
