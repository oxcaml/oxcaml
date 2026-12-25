(* TEST
 arch_arm64;
 include stdlib_upstream_compatible;
 flags = "-S";
 native;
*)

(* Bit fields on arm64: a shift and a mask (#8174) or a pair of shifts (#8548)
   is selected as a single [ubfx] or [sbfx] ([ubfm] or [sbfm]), and a field
   within a sign extension is taken from the unextended value (#8545). The
   program checks every [bf_] function against a reference whose shift amounts
   and masks are opaque, so that the reference is compiled without these
   rewrites; bitfield_extract.run then counts the [ubfm]/[sbfm] and [and]
   instructions of each [bf_] function in the generated assembly. *)

module I = Stdlib_upstream_compatible.Int64_u

(* A shift and a mask: one [ubfx]. *)
let[@inline never] bf_extract_middle w =
  I.logand (I.shift_right_logical w 16) #0x7ffL

let[@inline never] bf_extract_top_swapped w =
  I.logand #0x3fL (I.shift_right_logical w 56)

let[@inline never] bf_extract_asr w = I.logand (I.shift_right w 16) #0x7ffL

(* [lsb + width = 64]: the mask is redundant, a single [lsr] is enough. *)
let[@inline never] bf_mask_to_top w =
  I.logand (I.shift_right_logical w 1) #0x7fff_ffff_ffff_ffffL

(* Not rewritten: the mask is wider than the bits left after the shift, the mask
   is not a run of low bits, or there is no shift. *)
let[@inline never] bf_overlong_mask w =
  I.logand (I.shift_right_logical w 60) #0xffL

let[@inline never] bf_sparse_mask w =
  I.logand (I.shift_right_logical w 8) #0x5L

let[@inline never] bf_no_shift w = I.logand w #0xffL

(* A pair of shifts: one [sbfx] or [ubfx]. *)
let[@inline never] bf_sext_field w = I.shift_right (I.shift_left w 31) 32

let[@inline never] bf_zext_field w =
  I.shift_right_logical (I.shift_left w 31) 32

let[@inline never] bf_zext_low32 w =
  I.shift_right_logical (I.shift_left w 32) 32

(* Already a single [sbfm] before (sign extension). *)
let[@inline never] bf_sext_low32 w = I.shift_right (I.shift_left w 32) 32

(* Not rewritten: the right shift is smaller than the left one. *)
let[@inline never] bf_sext_insert w = I.shift_right (I.shift_left w 40) 8

(* Tagged integers: a [ubfx] and an [orr] of the tag bit. *)
let[@inline never] bf_tagged_middle x = (x lsr 16) land 0x7ff

let[@inline never] bf_tagged_asr x = (x asr 16) land 0x7ff

let[@inline never] bf_tagged_top x = (x lsr 56) land 0x3f

(* Not rewritten: the mask is not a run of low bits. *)
let[@inline never] bf_tagged_sparse x = (x lsr 8) land 0x5

(* The example of #8548: [Int32.of_int] untags and sign-extends with one
   [sbfx]. *)
external set32 : bytes -> int -> int32 -> unit = "%caml_bytes_set32u"

external swap32 : int32 -> int32 = "%bswap_int32"

let[@inline never] bf_int32_store b off x =
  set32 b off (swap32 (Int32.of_int x))

(* The example of #8545: the sign extension of the swapped [int32] does not
   affect bits 16 to 26, so they are extracted from the [rev] result directly.
   A field that crosses bit 32 still needs the sign extension. *)
let[@inline never] bf_swapped_field x =
  I.logand (I.shift_right_logical (I.of_int32 (swap32 x)) 16) #0x7ffL

let[@inline never] bf_swapped_crossing x =
  I.logand (I.shift_right_logical (I.of_int32 (swap32 x)) 24) #0xffffL

let o = Sys.opaque_identity

let inputs =
  let st = Random.State.make [| 8174 |] in
  [0L; 1L; -1L; Int64.min_int; Int64.max_int; 0xffffL; 0x8000_0000L]
  @ List.init 10_000 (fun _ -> Random.State.bits64 st)

let check_int64 name f reference =
  List.iter
    (fun x ->
      let got = I.to_int64 (f (I.of_int64 (o x))) in
      let expected = reference x in
      if not (Int64.equal got expected)
      then Printf.printf "%s %Lx: got %Lx, expected %Lx\n" name x got expected)
    inputs

let check_int name f reference =
  List.iter
    (fun x ->
      let x = Int64.to_int x in
      let got = f (o x) and expected = reference x in
      if got <> expected
      then Printf.printf "%s %x: got %x, expected %x\n" name x got expected)
    inputs

let check_swapped name f ~shift ~mask =
  List.iter
    (fun x ->
      let x = Int64.to_int32 x in
      let got = I.to_int64 (f (o x)) in
      let swapped = Int64.of_int32 (swap32 x) in
      let expected =
        Int64.logand (Int64.shift_right_logical swapped (o shift)) (o mask)
      in
      if not (Int64.equal got expected)
      then Printf.printf "%s %lx: got %Lx, expected %Lx\n" name x got expected)
    inputs

let check_int32_store () =
  let b = Bytes.make 4 '\000' in
  List.iter
    (fun x ->
      let x = Int64.to_int x in
      bf_int32_store b 0 (o x);
      let expected =
        String.init 4 (fun i ->
            Char.chr ((x lsr o (24 - (8 * i))) land o 0xff))
      in
      if not (String.equal (Bytes.to_string b) expected)
      then Printf.printf "bf_int32_store %x: wrong bytes\n" x)
    inputs

let () =
  let open Int64 in
  let field shift_right x s m = logand (shift_right x (o s)) (o m) in
  let shifts shift_right x a b = shift_right (shift_left x (o a)) (o b) in
  check_int64 "bf_extract_middle" bf_extract_middle (fun x ->
      field shift_right_logical x 16 0x7ffL);
  check_int64 "bf_extract_top_swapped" bf_extract_top_swapped (fun x ->
      field shift_right_logical x 56 0x3fL);
  check_int64 "bf_extract_asr" bf_extract_asr (fun x ->
      field shift_right x 16 0x7ffL);
  check_int64 "bf_mask_to_top" bf_mask_to_top (fun x ->
      field shift_right_logical x 1 max_int);
  check_int64 "bf_overlong_mask" bf_overlong_mask (fun x ->
      field shift_right_logical x 60 0xffL);
  check_int64 "bf_sparse_mask" bf_sparse_mask (fun x ->
      field shift_right_logical x 8 0x5L);
  check_int64 "bf_no_shift" bf_no_shift (fun x ->
      field shift_right_logical x 0 0xffL);
  check_int64 "bf_sext_field" bf_sext_field (fun x ->
      shifts shift_right x 31 32);
  check_int64 "bf_zext_field" bf_zext_field (fun x ->
      shifts shift_right_logical x 31 32);
  check_int64 "bf_zext_low32" bf_zext_low32 (fun x ->
      shifts shift_right_logical x 32 32);
  check_int64 "bf_sext_low32" bf_sext_low32 (fun x ->
      shifts shift_right x 32 32);
  check_int64 "bf_sext_insert" bf_sext_insert (fun x ->
      shifts shift_right x 40 8);
  let tagged shift_right x s m = shift_right x (o s) land o m in
  check_int "bf_tagged_middle" bf_tagged_middle (fun x ->
      tagged ( lsr ) x 16 0x7ff);
  check_int "bf_tagged_asr" bf_tagged_asr (fun x -> tagged ( asr ) x 16 0x7ff);
  check_int "bf_tagged_top" bf_tagged_top (fun x -> tagged ( lsr ) x 56 0x3f);
  check_int "bf_tagged_sparse" bf_tagged_sparse (fun x ->
      tagged ( lsr ) x 8 0x5);
  check_swapped "bf_swapped_field" bf_swapped_field ~shift:16 ~mask:0x7ffL;
  check_swapped "bf_swapped_crossing" bf_swapped_crossing ~shift:24
    ~mask:0xffffL;
  check_int32_store ();
  print_endline "results: ok"
