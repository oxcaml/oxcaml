(* TEST
 native;
*)

(* Accesses at [off + k] compute [b + off] once and put [k] in the offset of
   each load or store (oxcaml/oxcaml#8171). Each function is compared with the
   same accesses at opaque indices. *)

let o = Sys.opaque_identity

external get8u : bytes -> int -> char = "%bytes_unsafe_get"
external set8u : bytes -> int -> char -> unit = "%bytes_unsafe_set"
external get16u : bytes -> int -> int = "%caml_bytes_get16u"
external set16u : bytes -> int -> int -> unit = "%caml_bytes_set16u"
external get32u : bytes -> int -> int32 = "%caml_bytes_get32u"
external get64u : bytes -> int -> int64 = "%caml_bytes_get64u"
external set64u : bytes -> int -> int64 -> unit = "%caml_bytes_set64u"
external sget16u : string -> int -> int = "%caml_string_get16u"

type bigstring =
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

external bs_get16u : bigstring -> int -> int = "%caml_bigstring_get16u"
external bs_set32u : bigstring -> int -> int32 -> unit
  = "%caml_bigstring_set32u"

let[@inline never] sum16 b off =
  get16u b (off + 2) + get16u b (off + 4) + get16u b (off + 6)

let sum16_ref b off =
  get16u b (o (off + 2)) + get16u b (o (off + 4)) + get16u b (o (off + 6))

let[@inline never] bytes_back b off =
  Char.code (get8u b (off - 1)) + (Char.code (get8u b (off - 3)) lsl 8)

let bytes_back_ref b off =
  Char.code (get8u b (o (off - 1))) + (Char.code (get8u b (o (off - 3))) lsl 8)

let[@inline never] wide b off =
  Int64.add (get64u b (off + 8)) (Int64.of_int32 (get32u b (off + 1)))

let wide_ref b off =
  Int64.add (get64u b (o (off + 8))) (Int64.of_int32 (get32u b (o (off + 1))))

let[@inline never] string16 s off = sget16u s (off + 3) - sget16u s (off + 1)

let string16_ref s off = sget16u s (o (off + 3)) - sget16u s (o (off + 1))

let[@inline never] bigstring16 bs off = bs_get16u bs (off + 5) + bs_get16u bs off

let bigstring16_ref bs off = bs_get16u bs (o (off + 5)) + bs_get16u bs (o off)

let[@inline never] store b off x =
  set8u b (off + 7) (Char.unsafe_chr x);
  set16u b (off + 1) x;
  set64u b (off + 2) (Int64.of_int x)

let store_ref b off x =
  set8u b (o (off + 7)) (Char.unsafe_chr x);
  set16u b (o (off + 1)) x;
  set64u b (o (off + 2)) (Int64.of_int x)

let[@inline never] bigstring_store bs off x =
  bs_set32u bs (off + 4) x;
  bs_set32u bs (off - 2) (Int32.neg x)

let bigstring_store_ref bs off x =
  bs_set32u bs (o (off + 4)) x;
  bs_set32u bs (o (off - 2)) (Int32.neg x)

let len = 64

let failed = ref false

let check name off got expected =
  if got <> expected
  then (
    failed := true;
    Printf.printf "%s at %d: results differ\n" name off)

let () =
  let st = Random.State.make [| 8171 |] in
  let b = Bytes.init len (fun _ -> Char.chr (Random.State.int st 256)) in
  let s = Bytes.to_string b in
  let bs = Bigarray.Array1.create Bigarray.char Bigarray.c_layout len in
  Bytes.iteri (fun i c -> bs.{i} <- c) b;
  for off = 3 to len - 16 do
    check "sum16" off (sum16 b off) (sum16_ref b off);
    check "bytes_back" off (bytes_back b off) (bytes_back_ref b off);
    check "wide" off (wide b off) (wide_ref b off);
    check "string16" off (string16 s off) (string16_ref s off);
    check "bigstring16" off (bigstring16 bs off) (bigstring16_ref bs off);
    let x = Random.State.bits st in
    let got = Bytes.copy b and expected = Bytes.copy b in
    store got off x;
    store_ref expected off x;
    check "store" off got expected;
    let x = Random.State.bits32 st in
    let got = Bigarray.Array1.create Bigarray.char Bigarray.c_layout len in
    let expected = Bigarray.Array1.create Bigarray.char Bigarray.c_layout len in
    Bigarray.Array1.fill got 'a';
    Bigarray.Array1.fill expected 'a';
    bigstring_store got off x;
    bigstring_store_ref expected off x;
    check "bigstring_store" off got expected
  done;
  print_endline (if !failed then "results: FAILED" else "results: ok")
