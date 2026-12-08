(* TEST
 arch_arm64;
 include stdlib_upstream_compatible;
 flags = "-S";
 native;
*)

(* [(x lsr lsb) land (2^width - 1)] with [lsb + width <= 64] is selected as a
   single [ubfx] on arm64 (#8174), also for [asr] and for tagged integers. The
   program checks the results against references whose shift amounts and masks
   are opaque, so that they are not selected as [ubfx]; bitfield_extract.run
   then checks the generated assembly. *)

module I = Stdlib_upstream_compatible.Int64_u

(* Rewritten to a single [ubfx]. *)
let[@inline never] extract_middle w =
  I.logand (I.shift_right_logical w 16) #0x7ffL

let[@inline never] extract_top_swapped w =
  I.logand #0x3fL (I.shift_right_logical w 56)

let[@inline never] extract_asr w = I.logand (I.shift_right w 16) #0x7ffL

(* [lsb + width = 64]: the mask is redundant, a single [lsr] is enough. *)
let[@inline never] mask_to_top w =
  I.logand (I.shift_right_logical w 1) #0x7fff_ffff_ffff_ffffL

(* Not rewritten: the mask is wider than the bits left after the shift, the mask
   is not a run of low bits, or there is no shift. *)
let[@inline never] overlong_mask w =
  I.logand (I.shift_right_logical w 60) #0xffL

let[@inline never] sparse_mask w = I.logand (I.shift_right_logical w 8) #0x5L

let[@inline never] no_shift w = I.logand w #0xffL

(* Tagged integers: a [ubfx] and an [orr] of the tag bit. *)
let[@inline never] tagged_middle x = (x lsr 16) land 0x7ff

let[@inline never] tagged_asr x = (x asr 16) land 0x7ff

let[@inline never] tagged_top x = (x lsr 56) land 0x3f

(* Not rewritten: the mask is not a run of low bits. *)
let[@inline never] tagged_sparse x = (x lsr 8) land 0x5

let int64_inputs =
  let st = Random.State.make [| 8174 |] in
  [0L; 1L; -1L; Int64.min_int; Int64.max_int; 0xffffL]
  @ List.init 10_000 (fun _ -> Random.State.bits64 st)

let check_int64 name f ~shift ~mask ~arith =
  let shift = Sys.opaque_identity shift and mask = Sys.opaque_identity mask in
  let shift_right =
    if arith then Int64.shift_right else Int64.shift_right_logical
  in
  List.iter
    (fun x ->
      let got = I.to_int64 (f (I.of_int64 (Sys.opaque_identity x))) in
      let expected = Int64.logand (shift_right x shift) mask in
      if not (Int64.equal got expected)
      then Printf.printf "%s %Lx: got %Lx, expected %Lx\n" name x got expected)
    int64_inputs

let check_int name f ~shift ~mask ~arith =
  let shift = Sys.opaque_identity shift and mask = Sys.opaque_identity mask in
  List.iter
    (fun x ->
      let x = Int64.to_int x in
      let got = f (Sys.opaque_identity x) in
      let expected = (if arith then x asr shift else x lsr shift) land mask in
      if got <> expected
      then Printf.printf "%s %x: got %x, expected %x\n" name x got expected)
    int64_inputs

let () =
  let arith = false in
  check_int64 "extract_middle" extract_middle ~shift:16 ~mask:0x7ffL ~arith;
  check_int64 "extract_top_swapped" extract_top_swapped ~shift:56 ~mask:0x3fL
    ~arith;
  check_int64 "extract_asr" extract_asr ~shift:16 ~mask:0x7ffL ~arith:true;
  check_int64 "mask_to_top" mask_to_top ~shift:1 ~mask:Int64.max_int ~arith;
  check_int64 "overlong_mask" overlong_mask ~shift:60 ~mask:0xffL ~arith;
  check_int64 "sparse_mask" sparse_mask ~shift:8 ~mask:0x5L ~arith;
  check_int64 "no_shift" no_shift ~shift:0 ~mask:0xffL ~arith;
  check_int "tagged_middle" tagged_middle ~shift:16 ~mask:0x7ff ~arith;
  check_int "tagged_asr" tagged_asr ~shift:16 ~mask:0x7ff ~arith:true;
  check_int "tagged_top" tagged_top ~shift:56 ~mask:0x3f ~arith;
  check_int "tagged_sparse" tagged_sparse ~shift:8 ~mask:0x5 ~arith;
  print_endline "results: ok"
