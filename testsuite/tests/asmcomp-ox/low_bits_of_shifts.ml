(* TEST
 native;
*)

(* When only the low bits of a right shift are used (under a mask, or stored
   in a narrow field), only the low bits of its argument matter. Sign and zero
   extensions inside the argument can then be dropped. Each function is
   compared with the same computation on opaque shift amounts and masks. *)

let o = Sys.opaque_identity

external get32 : bytes -> int -> int32 = "%caml_bytes_get32u"
external swap32 : int32 -> int32 = "%bswap_int32"

(* oxcaml/oxcaml#8184 *)
let[@inline never] swapped_field b off =
  (Int32.to_int (swap32 (get32 b off)) lsr 16) land 0x7ff

let swapped_field_ref b off =
  (Int32.to_int (swap32 (get32 b off)) lsr o 16) land o 0x7ff

let[@inline never] sext_lsr x =
  Int64.(logand (shift_right_logical (shift_right (shift_left x 32) 31) 16))
    0x7ffL

let sext_lsr_ref x =
  Int64.(
    logand
      (shift_right_logical (shift_right (shift_left x (o 32)) (o 31)) (o 16))
      (o 0x7ffL))

(* The field reaches bit 31, the top bit kept by the sign extension. *)
let[@inline never] sext_top x =
  Int64.(logand (shift_right_logical (shift_right (shift_left x 32) 32) 20))
    0xfffL

let sext_top_ref x =
  Int64.(
    logand
      (shift_right_logical (shift_right (shift_left x (o 32)) (o 32)) (o 20))
      (o 0xfffL))

(* The field includes bit 32, which comes from the sign extension. *)
let[@inline never] sext_past_top x =
  Int64.(logand (shift_right_logical (shift_right (shift_left x 32) 32) 20))
    0x1fffL

let sext_past_top_ref x =
  Int64.(
    logand
      (shift_right_logical (shift_right (shift_left x (o 32)) (o 32)) (o 20))
      (o 0x1fffL))

let[@inline never] zext_asr x =
  Int64.(logand (shift_right (shift_right_logical (shift_left x 16) 16) 8))
    0xffffL

let zext_asr_ref x =
  Int64.(
    logand
      (shift_right (shift_right_logical (shift_left x (o 16)) (o 16)) (o 8))
      (o 0xffffL))

let[@inline never] zext_asr_past_top x =
  Int64.(logand (shift_right (shift_right_logical (shift_left x 16) 16) 40))
    0xffffL

let zext_asr_past_top_ref x =
  Int64.(
    logand
      (shift_right (shift_right_logical (shift_left x (o 16)) (o 16)) (o 40))
      (o 0xffffL))

let[@inline never] store_sext_lsr b x =
  Bytes.set_int16_le b 0
    (Int64.to_int
       Int64.(shift_right_logical (shift_right (shift_left x 32) 30) 8))

let store_sext_lsr_ref b x =
  Bytes.set_int16_le b 0
    (Int64.to_int
       Int64.(
         shift_right_logical (shift_right (shift_left x (o 32)) (o 30)) (o 8)))

let[@inline never] int32_field x =
  Int32.to_int (Int32.shift_right x 5) land 0x3ff

let int32_field_ref x = Int32.to_int (Int32.shift_right x (o 5)) land o 0x3ff

let failed = ref false

let check name to_string f f_ref x =
  let got = f x and expected = f_ref x in
  if got <> expected
  then (
    failed := true;
    Printf.printf "%s %s: got %s, expected %s\n" name (to_string x)
      (to_string got) (to_string expected))

let check64 name f f_ref x = check name (Printf.sprintf "%Lx") f f_ref x

let check_int name f f_ref x =
  let got = f x and expected = f_ref x in
  if got <> expected
  then (
    failed := true;
    Printf.printf "%s %Lx: got %x, expected %x\n" name x got expected)

let b = Bytes.create 4

let b_ref = Bytes.create 2

let b_got = Bytes.create 2

let test x =
  Bytes.set_int32_le b 0 (Int64.to_int32 x);
  check_int "swapped_field" (fun _ -> swapped_field b 0)
    (fun _ -> swapped_field_ref b 0) x;
  check64 "sext_lsr" sext_lsr sext_lsr_ref x;
  check64 "sext_top" sext_top sext_top_ref x;
  check64 "sext_past_top" sext_past_top sext_past_top_ref x;
  check64 "zext_asr" zext_asr zext_asr_ref x;
  check64 "zext_asr_past_top" zext_asr_past_top zext_asr_past_top_ref x;
  check_int "store_sext_lsr"
    (fun x -> store_sext_lsr b_got x; Bytes.get_uint16_le b_got 0)
    (fun x -> store_sext_lsr_ref b_ref x; Bytes.get_uint16_le b_ref 0)
    x;
  check_int "int32_field"
    (fun x -> int32_field (Int64.to_int32 x))
    (fun x -> int32_field_ref (Int64.to_int32 x))
    x

let () =
  List.iter test
    [ 0L; 1L; -1L; Int64.min_int; Int64.max_int; 0x8000_0000L;
      0x7fff_ffffL; 0xffff_ffffL; 0x1_0000_0000L; 0x0000_8000_0000_0000L;
      0x0000_7fff_ffff_ffffL; 0x5555_5555_5555_5555L; 0xaaaa_aaaa_aaaa_aaaaL ];
  let st = Random.State.make [| 8184 |] in
  for _ = 1 to 10_000 do
    test (Random.State.bits64 st)
  done;
  print_endline (if !failed then "results: FAILED" else "results: ok")
